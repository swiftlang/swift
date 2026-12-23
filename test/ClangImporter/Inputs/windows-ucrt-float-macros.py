#!/usr/bin/env python3
#
# Helper for windows-ucrt-float-macros.swift.
#
#   generate <__float_float.h>  Print a header that asks Clang to dump the
#                               state of each macro that Clang's <float.h>
#                               defines.
#   check <dump>                Check that no macro has more than one active
#                               definition in the dump.

import re
import sys


def generate(path):
    names = []
    with open(path) as f:
        for name in re.findall(r"^\s*#\s*define\s+(\w+)", f.read(), re.M):
            if name.startswith("__CLANG") or name in names:
                continue
            names.append(name)
    print("#include <float.h>")
    for name in names:
        print("#pragma clang __debug macro %s" % name)


def check(path):
    state = {}
    current = None
    with open(path) as f:
        for line in f:
            m = re.match(r"MacroState \S+ (\w+)", line)
            if m:
                current = m.group(1)
                state[current] = 0
            elif current and re.match(r"\s*ModuleMacro \S+ \S+ active", line):
                state[current] += 1

    ambiguous = sorted(n for n, count in state.items() if count > 1)
    if ambiguous:
        print("macros with more than one active definition: " +
              ", ".join(ambiguous))
        return 1
    if sum(1 for count in state.values() if count == 1) < 20:
        print("too few macros found in %s; did the dump fail?" % path)
        return 1
    return 0


if __name__ == "__main__":
    if len(sys.argv) == 3 and sys.argv[1] == "generate":
        generate(sys.argv[2])
    elif len(sys.argv) == 3 and sys.argv[1] == "check":
        sys.exit(check(sys.argv[2]))
    else:
        sys.exit("usage: %s generate <header> | check <dump>" % sys.argv[0])
