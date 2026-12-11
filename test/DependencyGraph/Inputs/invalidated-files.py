#!/usr/bin/env python3
"""Decide which files swift-driver recompiles after an edit.

Usage:
  invalidated-files.py DEPENDENCY_TOOL --edit OLD NEW [--edit OLD NEW]...
                       --users USER...

Each `--edit` names a graph before and after a change: one file's
`.swiftdeps`, or a `.swiftmodule` with its embedded module dependency graph.
OLD may be `-` when the file is new. Pass several `--edit`s to model later
waves: a file that recompiled in an earlier wave is an edit of its own, with
its `.swiftdeps` compiled against the old and the new sources. Each USER is the
`.swiftdeps` of a file compiled against the old sources.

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
path in its name, so an edit's OLD and NEW Node 0 are matched by kind.
"""

import os
import re
import subprocess
import sys
import tempfile


def to_yaml(tool, path, tmpdir):
    out = os.path.join(tmpdir, '%d.yaml' % len(os.listdir(tmpdir)))
    subprocess.check_call([tool, '--to-yaml', '--input-filename=' + path,
                           '--output-filename=' + out])
    return out


def parse(path):
    nodes = []
    cur = None
    pending = None  # A `defsIDependUpon` list that wraps onto more lines.
    with open(path) as f:
        for line in f:
            s = line.strip()
            if pending is not None:
                pending += ' ' + s
                if ']' in s:
                    cur['deps'] = [int(x) for x in re.findall(r'\d+', pending)]
                    pending = None
                continue
            if s.startswith('- key:'):
                cur = {'fp': None, 'deps': [], 'provides': False}
                nodes.append(cur)
                continue
            if cur is None or ':' not in s:
                continue
            field, value = s.split(':', 1)
            value = value.strip()
            if field in ('kind', 'aspect'):
                cur[field] = value
            elif field in ('context', 'name'):
                cur[field] = value.strip("'")
            elif field == 'fingerprint':
                cur['fp'] = value
            elif field == 'sequenceNumber':
                cur['seq'] = int(value)
            elif field == 'isProvides':
                cur['provides'] = value == 'true'
            elif field == 'defsIDependUpon':
                if ']' in value:
                    cur['deps'] = [int(x) for x in re.findall(r'\d+', value)]
                else:
                    pending = value
    return nodes


def key(node, source_file_name=None):
    name = node['name']
    if node['kind'] == 'sourceFileProvide' and source_file_name is not None:
        name = source_file_name
    return (node['kind'], node['aspect'], node['context'], name)


def describe(k):
    kind, aspect, context, name = k
    inner = ', '.join(x for x in (context, name) if x)
    suffix = '' if aspect == 'interface' else '[implementation]'
    return '%s%s(%s)' % (kind, suffix, inner)


def add_arcs(uses, owner, nodes, source_file_name):
    """Record def->use arcs: uses[def key] holds (owner, use key) pairs."""
    by_seq = {n['seq']: n for n in nodes}
    for n in nodes:
        for d in n['deps']:
            def_key = key(by_seq[d], source_file_name)
            if def_key[0] == 'externalDepend':
                continue
            uses.setdefault(def_key, set()).add(
                (owner, key(n, source_file_name)))


def directly_invalidated(old, new, source_file_name):
    old_provides = {key(n, source_file_name): n for n in old if n['provides']}
    new_provides = {key(n, source_file_name): n for n in new if n['provides']}
    result = set()
    for k, n in new_provides.items():
        o = old_provides.get(k)
        if o is None:
            result.add(k)  # New.
        elif n['fp'] is not None and n['fp'] != o['fp']:
            result.add(k)  # Changed. A missing new fingerprint is ignored.
    result.update(k for k in old_provides if k not in new_provides)
    return result


def main():
    args = sys.argv[1:]
    tool = args.pop(0)
    edits, users = [], []
    while args:
        flag = args.pop(0)
        if flag == '--edit':
            edits.append((args.pop(0), args.pop(0)))
        elif flag == '--users':
            users, args = args, []
        else:
            sys.exit('unexpected argument: ' + flag)

    uses = {}
    work = []  # Traced (owner, key) pairs still to expand.
    traced = {}  # (owner, key) -> the def keys whose arcs reached it.
    with tempfile.TemporaryDirectory() as tmpdir:
        for i, (old_path, new_path) in enumerate(edits):
            owner = 'edit%d' % i
            old = [] if old_path == '-' else parse(
                to_yaml(tool, old_path, tmpdir))
            new = parse(to_yaml(tool, new_path, tmpdir))
            add_arcs(uses, owner, old, owner)
            add_arcs(uses, owner, new, owner)
            for k in directly_invalidated(old, new, owner):
                traced[(owner, k)] = set()
                work.append((owner, k))
        names = []
        for i, user in enumerate(users):
            names.append(os.path.splitext(os.path.basename(user))[0])
            add_arcs(uses, 'user%d' % i,
                     parse(to_yaml(tool, user, tmpdir)), None)

    while work:
        _, def_key = work.pop()
        for use in uses.get(def_key, ()):
            if use not in traced:
                traced[use] = set()
                work.append(use)
            traced[use].add(def_key)

    for i, name in enumerate(names):
        causes = set()
        for (owner, _), reached_by in traced.items():
            if owner == 'user%d' % i:
                causes |= reached_by
        if causes:
            print('%s: recompile (%s)' % (
                name, ', '.join(sorted(describe(k) for k in causes))))
        else:
            print('%s: skip' % name)


if __name__ == '__main__':
    main()
