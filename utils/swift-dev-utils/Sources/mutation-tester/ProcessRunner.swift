//===--- ProcessRunner.swift - Run a sub-process with a timeout -----------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import Foundation

struct ProcessResult {
  enum Termination {
    case exited(Int32)
    case signaled(Int32)
    case timedOut
  }
  let termination: Termination
  let duration: TimeInterval

  var succeeded: Bool {
    if case .exited(0) = termination { return true }
    return false
  }
}

struct ProcessError: Error, CustomStringConvertible {
  let description: String
}

/// The maximum number of concurrently running sub-processes.
let maxConcurrentProcesses = 256

/// The process groups of the currently running sub-processes (0 = unused slot).
/// Used to kill all descendants (e.g. `sil-opt` processes spawned by lit) on timeout or interrupt.
/// It's a plain C array, because it's read from a signal handler.
nonisolated(unsafe) let runningProcessGroups: UnsafeMutablePointer<pid_t> = {
  let p = UnsafeMutablePointer<pid_t>.allocate(capacity: maxConcurrentProcesses)
  p.initialize(repeating: 0, count: maxConcurrentProcesses)
  return p
}()

/// Kills all running sub-processes. Async-signal-safe.
func killAllProcessGroups() {
  for i in 0..<maxConcurrentProcesses where runningProcessGroups[i] != 0 {
    kill(-runningProcessGroups[i], SIGKILL)
  }
}

/// Runs `arguments` (looked up in `PATH`) in a new process group and writes
/// stdout and stderr to `logFile`.
/// The whole process group is killed if it doesn't finish within `timeout` seconds.
/// `slot` must be unique among concurrently running processes.
func runProcess(_ arguments: [String], logFile: URL, timeout: TimeInterval, slot: Int = 0) throws -> ProcessResult {
  precondition(slot >= 0 && slot < maxConcurrentProcesses)
  let header = "$ " + arguments.map(shellQuoted).joined(separator: " ") + "\n\n"
  try header.write(to: logFile, atomically: false, encoding: .utf8)

  var fileActions: posix_spawn_file_actions_t? = nil
  posix_spawn_file_actions_init(&fileActions)
  defer { posix_spawn_file_actions_destroy(&fileActions) }
  posix_spawn_file_actions_addopen(&fileActions, 0, "/dev/null", O_RDONLY, 0)
  posix_spawn_file_actions_addopen(&fileActions, 1, logFile.path, O_WRONLY | O_APPEND, 0)
  posix_spawn_file_actions_adddup2(&fileActions, 1, 2)

  var attributes: posix_spawnattr_t? = nil
  posix_spawnattr_init(&attributes)
  defer { posix_spawnattr_destroy(&attributes) }
  posix_spawnattr_setflags(&attributes, Int16(POSIX_SPAWN_SETPGROUP | POSIX_SPAWN_SETSIGDEF))
  posix_spawnattr_setpgroup(&attributes, 0)
  var defaultSignals = sigset_t()
  sigfillset(&defaultSignals)
  posix_spawnattr_setsigdefault(&attributes, &defaultSignals)

  var argv: [UnsafeMutablePointer<CChar>?] = arguments.map { strdup($0) }
  argv.append(nil)
  defer { argv.forEach { free($0) } }

  var pid: pid_t = 0
  let spawnResult = posix_spawnp(&pid, arguments[0], &fileActions, &attributes, argv, environ)
  guard spawnResult == 0 else {
    throw ProcessError(description: "cannot run \(arguments[0]): \(String(cString: strerror(spawnResult)))")
  }
  runningProcessGroups[slot] = pid
  defer { runningProcessGroups[slot] = 0 }

  let start = Date()
  var status: Int32 = 0
  while true {
    let waitResult = waitpid(pid, &status, WNOHANG)
    if waitResult == pid {
      break
    }
    if waitResult < 0 && errno != EINTR {
      throw ProcessError(description: "waitpid failed: \(String(cString: strerror(errno)))")
    }
    if Date().timeIntervalSince(start) > timeout {
      kill(-pid, SIGKILL)
      _ = waitpid(pid, &status, 0)
      return ProcessResult(termination: .timedOut, duration: Date().timeIntervalSince(start))
    }
    usleep(50_000)
  }
  // Kill left-over descendants, if any.
  kill(-pid, SIGKILL)

  let duration = Date().timeIntervalSince(start)
  // The WIFEXITED/WEXITSTATUS/WTERMSIG macros are not imported into Swift.
  let signal = status & 0x7f
  if signal == 0 {
    return ProcessResult(termination: .exited((status >> 8) & 0xff), duration: duration)
  }
  return ProcessResult(termination: .signaled(signal), duration: duration)
}

private func shellQuoted(_ argument: String) -> String {
  if argument.allSatisfy({ $0.isLetter || $0.isNumber || "-_./=+:,@".contains($0) }) {
    return argument
  }
  return "'" + argument.replacingOccurrences(of: "'", with: "'\\''") + "'"
}
