#!/usr/bin/env python3
# Evaluate utils/remote-run exits when the remote `rm` and `mkdir` commands fail.

import signal
import subprocess
import sys

# Runs in a child process, to distinguish an exit from a signal.
CHILD = r'''
import importlib.machinery
import importlib.util
import sys

path, mode = sys.argv[1:3]
sys.dont_write_bytecode = True
loader = importlib.machinery.SourceFileLoader("remote_run", path)
spec = importlib.util.spec_from_loader("remote_run", loader)
remote_run = importlib.util.module_from_spec(spec)
loader.exec_module(remote_run)

# Stand-in for ssh.
remote_run.LocalCommandRunner.remote_invocation = (
    lambda self, command: ["sh", "-c", "exit 255"])

if mode == "mkdir":
    remote_run.LocalCommandRunner().mkdirs_remote(["/unused"])
elif mode == "rm":
    sys.argv = ["remote-run", "--debug-as-local",
                "--remote-dir", "/unused-REMOTE",
                "--output-prefix", "/unused-OUTPUT",
                "true"]
    remote_run.main()
elif mode == "command":
    remote_run._exit_propagating_remote_signal(255, "", "")
'''

def run(mode):
    return subprocess.run([sys.executable, "-c", CHILD, sys.argv[1], mode],
                          stdout=subprocess.DEVNULL,
                          stderr=subprocess.DEVNULL).returncode

failed = False
for mode, expected in (("mkdir", 255),
                       ("rm", 255),
                       # Control: the command under test still dies of a signal.
                       ("command", -signal.SIGTERM)):
    actual = run(mode)
    if actual != expected:
        failed = True
        print("%s: expected status %d, got %d" % (mode, expected, actual))

sys.exit(1 if failed else 0)
