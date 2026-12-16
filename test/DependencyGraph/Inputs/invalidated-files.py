#!/usr/bin/env python3
"""Decide which files swift-driver recompiles after an edit.

Usage:
  invalidated-files.py DEPENDENCY_TOOL --edit OLD NEW [--edit OLD NEW]...
                       [--candidate OLD NEW]... --users USER...

Each `--edit` names a graph before and after an initial change: one file's
`.swiftdeps`, or a `.swiftmodule` with its embedded module dependency graph.
OLD may be `-` when the file is new.

Each `--candidate` names a downstream file's `.swiftdeps` before and after
recompilation (OLD against old sources, NEW against new sources). Its OLD arcs
are loaded up front, and its NEW graph is integrated in a subsequent wave only
if an earlier wave traces an invalidated key into that candidate—matching
swift-driver's multi-wave scheduling.

Each USER is the `.swiftdeps` of a file compiled against the old sources.

For each USER, in order, this prints one line:

  <user>: recompile (<invalidated keys that reach it>)
  <user>: skip

where <user> is the file name without its extension.

The logic mirrors swift-driver (Sources/SwiftDriver/IncrementalCompilation):
- Integrator.swift: a provided node that is new or has disappeared is
  invalidated. So is a node whose new fingerprint differs from its old one, or
  that only gained a fingerprint. A node without a new fingerprint is
  `.missing`, which is logged but not invalidated.
- Tracer.swift: starting at every invalidated node, follow def->use arcs, keyed
  by the def's dependency key, through every graph given here. Old and new
  arcs both count, because NodeFinder.record only ever adds arcs.
- ModuleDependencyGraph.collectInputsUsingInvalidated: a file recompiles if a
  traced node belongs to it.

A graph's source-file node (`sourceFileProvide`, "Node 0") embeds an output
path in its name, so an edit's or candidate's OLD and NEW Node 0 are matched by
kind.
"""

import argparse
import json
import os
import subprocess


def load_graphs(tool, paths):
    unique = list(dict.fromkeys(p for p in paths if p != '-'))
    if not unique:
        return {}
    cmd = [tool, '--to-jsonl', '--output-filename=-']
    for p in unique:
        cmd.append('--input-filename=' + p)
    raw = subprocess.check_output(cmd).decode('utf-8').rstrip('\n')
    lines = raw.split('\n') if raw else []
    if len(lines) != len(unique):
        raise RuntimeError(
            'Expected %d graphs from swift-dependency-tool, got %d'
            % (len(unique), len(lines))
        )
    return {p: json.loads(line)['allNodes'] for p, line in zip(unique, lines)}


def key(node, owner):
    k = node['key']
    name = owner if k['kind'] == 'sourceFileProvide' else k['name']
    return (k['kind'], k['aspect'], k['context'], name)


def describe(k):
    kind, aspect, context, name = k
    inner = ', '.join(x for x in (context, name) if x)
    suffix = '' if aspect == 'interface' else '[implementation]'
    return '%s%s(%s)' % (kind, suffix, inner)


def add_arcs(uses, owner, nodes):
    """Record def->use arcs: uses[def key] holds (owner, use key) pairs."""
    key_by_seq = {n['sequenceNumber']: key(n, owner) for n in nodes}
    for n in nodes:
        defs = n['defsIDependUpon']
        if not defs:
            continue
        use = (owner, key_by_seq[n['sequenceNumber']])
        for d in defs:
            def_key = key_by_seq[d]
            if def_key[0] == 'externalDepend':
                continue
            uses.setdefault(def_key, set()).add(use)


def directly_invalidated(old, new, owner):
    old_provides = {key(n, owner): n for n in old if n['isProvides']}
    new_provides = {key(n, owner): n for n in new if n['isProvides']}
    result = set()
    for k, n in new_provides.items():
        o = old_provides.get(k)
        new_fp = n.get('fingerprint')
        if o is None:
            result.add(k)  # New.
        elif new_fp is not None and new_fp != o.get('fingerprint'):
            result.add(k)  # Changed. A missing new fingerprint is ignored.
    result.update(k for k in old_provides if k not in new_provides)
    return result


def integrate_new(uses, work, traced, owner, old, new):
    add_arcs(uses, owner, new)
    # Re-queue every directly invalidated node even if traced in an earlier
    # wave, matching swift-driver's Integrator.ensureGraphWillRetrace().
    for k in directly_invalidated(old, new, owner):
        traced.add((owner, k))
        work.append(k)


def trace_to_fixpoint(uses, work, traced, causes_by_owner):
    expanded = set()
    while work:
        def_key = work.pop()
        if def_key in expanded:
            continue
        expanded.add(def_key)
        for use in uses.get(def_key, ()):
            if use not in traced:
                traced.add(use)
                work.append(use[1])
            causes_by_owner.setdefault(use[0], set()).add(def_key)


def main():
    parser = argparse.ArgumentParser(
        description='Replay swift-driver incremental invalidation over graphs.'
    )
    parser.add_argument('tool', help='Path to swift-dependency-tool')
    parser.add_argument('--edit', action='append', nargs=2, default=[],
                        metavar=('OLD', 'NEW'))
    parser.add_argument('--candidate', action='append', nargs=2, default=[],
                        metavar=('OLD', 'NEW'))
    parser.add_argument('--users', nargs='+', default=[])
    opts = parser.parse_args()

    all_paths = [p for pair in opts.edit + opts.candidate for p in pair]
    all_paths.extend(opts.users)
    graphs = load_graphs(opts.tool, all_paths)

    uses = {}
    work = []  # Invalidated def_keys still to expand.
    traced = set()  # Traced (owner, key) pairs.
    causes_by_owner = {}  # owner -> set of def_keys whose arcs reached it.

    for i, (old_path, new_path) in enumerate(opts.edit):
        owner = 'edit%d' % i
        old = [] if old_path == '-' else graphs[old_path]
        add_arcs(uses, owner, old)
        integrate_new(uses, work, traced, owner, old, graphs[new_path])

    pending = []
    for i, (old_path, new_path) in enumerate(opts.candidate):
        owner = 'cand%d' % i
        old = graphs[old_path]
        add_arcs(uses, owner, old)
        pending.append((owner, old, graphs[new_path]))

    names = []
    for i, user in enumerate(opts.users):
        names.append(os.path.splitext(os.path.basename(user))[0])
        add_arcs(uses, 'user%d' % i, graphs[user])

    # Multi-wave trace: integrate a candidate's post-recompile graph only after
    # an earlier wave traces an invalidated key into that candidate.
    while work:
        trace_to_fixpoint(uses, work, traced, causes_by_owner)
        triggered, still_pending = [], []
        for entry in pending:
            if causes_by_owner.get(entry[0]):
                triggered.append(entry)
            else:
                still_pending.append(entry)
        pending = still_pending
        if not triggered:
            break
        for owner, old, new in triggered:
            integrate_new(uses, work, traced, owner, old, new)

    for i, name in enumerate(names):
        causes = causes_by_owner.get('user%d' % i)
        if causes:
            print('%s: recompile (%s)' % (
                name, ', '.join(sorted(describe(k) for k in causes))))
        else:
            print('%s: skip' % name)


if __name__ == '__main__':
    main()
