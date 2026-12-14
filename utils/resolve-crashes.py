#!/usr/bin/env python3

# A small utility to take the output of a Swift validation test run
# where some compiler crashers have been fixed, and move them into the
# "fixed" testsuite, removing the "--crash" in the process.

import os
import re
import sys


def execute_cmd(cmd):
    print(cmd)
    os.system(cmd)


# The regular expression we use to match compiler-crasher lines.
regex = re.compile(r'.*Swift(.*) :: crashers/(.*\.swift|.*\.sil).*')

# Matches the name of an input file or directory that a crasher references.
inputs_regex = re.compile(r'%S/Inputs/([^/\s]+)')

def referenced_inputs(path):
    with open(path) as f:
        return set(inputs_regex.findall(f.read()))


def is_input_referenced(test_dir, input_name):
    for name in os.listdir(test_dir):
        path = os.path.join(test_dir, name)
        if not name.endswith(('.swift', '.sil')) or not os.path.isfile(path):
            continue
        if input_name in referenced_inputs(path):
            return True
    return False


# Take the output of lit as standard input. lit can list a test more than
# once, e.g. again in its "Failed Tests" summary.
tests = {}
for line in sys.stdin:
    match = regex.match(line)
    if match:
        filename = match.group(2)
        from_filename = 'validation-test/crashers/%s' % filename
        tests[from_filename] = 'validation-test/crashers_fixed/%s' % filename

# Maps each input that a fixed crasher references to its new paths.
inputs = {}

for from_filename, to_filename in tests.items():
    if not os.path.isfile(from_filename):
        print('warning: %s does not exist, skipping' % from_filename)
        continue

    # Move the test over to the fixed suite.
    to_dir = os.path.dirname(to_filename)
    os.makedirs(to_dir, exist_ok=True)
    git_mv_cmd = 'git mv %s %s' % (from_filename, to_filename)
    execute_cmd(git_mv_cmd)

    from_dir = os.path.dirname(from_filename)
    for name in referenced_inputs(to_filename):
        from_input = os.path.join(from_dir, 'Inputs', name)
        to_input = os.path.join(to_dir, 'Inputs', name)
        inputs.setdefault(from_input, set()).add(to_input)

    # Replace "not --crash %target-swift-ide-test" with "%target-swift-ide-test".
    sed_replace_not_cmd = 'sed -e "s/not --crash %s/%s/" -i "" %s' % (
        "%target-swift-ide-test", "%target-swift-ide-test", to_filename)
    execute_cmd(sed_replace_not_cmd)

    # Replace "not --crash" with "not".
    sed_replace_not_cmd = 'sed -e "s/not --crash/not/" -i "" %s' % (
        to_filename)
    execute_cmd(sed_replace_not_cmd)

    # Remove "// XFAIL: whatever" lines.
    sed_remove_xfail_cmd = 'sed -e "s|^//.*XFAIL.*$||g" -i "" %s' % (
        to_filename)
    execute_cmd(sed_remove_xfail_cmd)

    # Remove "// REQUIRES: asserts" lines.
    sed_remove_requires_asserts_cmd = \
        'sed -e "s|^//.*REQUIRES: asserts.*$||g" -i "" %s' % (to_filename)
    execute_cmd(sed_remove_requires_asserts_cmd)

    # "git add" the result.
    git_add_cmd = 'git add %s' % (to_filename)
    execute_cmd(git_add_cmd)

# Copy any inputs that are required for the fixed crasher, deleting from
# crashers if it's the last remaining use.
for from_input, to_inputs in sorted(inputs.items()):
    if not os.path.exists(from_input):
        print('warning: input %s does not exist, skipping' % from_input)
        continue
    for to_input in sorted(to_inputs):
        if os.path.exists(to_input):
            continue
        os.makedirs(os.path.dirname(to_input), exist_ok=True)
        execute_cmd('cp -R %s %s' % (from_input, to_input))
        execute_cmd('git add %s' % to_input)
    test_dir = os.path.dirname(os.path.dirname(from_input))
    if not is_input_referenced(test_dir, os.path.basename(from_input)):
        execute_cmd('git rm -r -q %s' % from_input)
