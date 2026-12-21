//===--- SourceFileGuard.swift - Restore instrumented source files --------===//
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

/// Makes sure that instrumented source files are always restored to their original content:
///
/// * at the end of the run, after all tests have run (`restore()`),
/// * on SIGINT/SIGTERM/SIGHUP (via a signal handler),
/// * after a hard crash of the tool (via a journal directory, which is checked when the tool
///   starts the next time, see `recoverFromJournal`).
struct SourceFileGuard {
  private let journalDirectory: URL

  init(journalDirectory: URL) {
    self.journalDirectory = journalDirectory
  }

  private func pathFile(_ index: Int) -> URL { journalDirectory.appendingPathComponent("\(index).path") }
  private func originalFile(_ index: Int) -> URL { journalDirectory.appendingPathComponent("\(index).original") }

  /// If `restoreSources` is false, the instrumented files are not restored on interrupt.
  static func installSignalHandlers(restoreSources: Bool) {
    restoreOnInterrupt = restoreSources
    // Also restore the files if the tool itself crashes.
    for sig in [SIGINT, SIGTERM, SIGHUP, SIGTRAP, SIGABRT, SIGILL, SIGSEGV, SIGBUS] {
      signal(sig) { sig in
        killAllProcessGroups()
        // Only use string literals: no allocations in a signal handler.
        let message: StaticString
        if !restoreOnInterrupt {
          message = pendingRestores.isEmpty
            ? "\naborted\n"
            : "\naborted: the source files are still instrumented; restore them with --restore-sources\n"
        } else if restorePendingFiles() {
          message = "\naborted: restored the original source files; the compiler may still be instrumented; rebuild it with ninja\n"
        } else {
          message = "\naborted: the compiler may still be instrumented; rebuild it with ninja\n"
        }
        _ = write(2, message.utf8Start, message.utf8CodeUnitCount)
        _exit(128 + sig)
      }
    }
  }

  /// Restores files which were left instrumented by a previous (crashed) run of the tool.
  /// Returns the paths of the restored files.
  func recoverFromJournal() throws -> [String] {
    let fm = FileManager.default
    guard fm.fileExists(atPath: journalDirectory.path) else {
      return []
    }
    var restored: [String] = []
    var index = 0
    while fm.fileExists(atPath: pathFile(index).path) {
      let path = try String(contentsOf: pathFile(index), encoding: .utf8)
      let original = try Data(contentsOf: originalFile(index))
      let fileURL = URL(fileURLWithPath: path)
      // The signal handler restores the files, but leaves the journal.
      if (try? Data(contentsOf: fileURL)) != original {
        try original.write(to: fileURL)
        restored.append(path)
      }
      index += 1
    }
    try fm.removeItem(at: journalDirectory)
    return restored
  }

  /// Writes the `instrumented` contents to the files. `originals` maps file paths to their
  /// original contents.
  func writeInstrumented(_ instrumented: [String: [UInt8]], originals: [String: String]) throws {
    let fm = FileManager.default
    if pendingRestores.isEmpty {
      // First time: save the originals in the journal.
      try? fm.removeItem(at: journalDirectory)
      try fm.createDirectory(at: journalDirectory, withIntermediateDirectories: true)
      for (index, file) in originals.keys.sorted().enumerated() {
        let original = originals[file]!
        try Data(original.utf8).write(to: originalFile(index))
        try file.write(to: pathFile(index), atomically: true, encoding: .utf8)
        pendingRestores.append(PendingRestore(path: Array(file.utf8CString), contents: Array(original.utf8)))
      }
    }
    for (file, contents) in instrumented {
      try Data(contents).write(to: URL(fileURLWithPath: file))
    }
  }

  /// True if there are instrumented files which are not restored yet.
  var hasInstrumentedFiles: Bool { !pendingRestores.isEmpty }

  /// Restores the original contents of all instrumented files.
  func restore() throws {
    for pending in pendingRestores {
      let path = String(decoding: pending.path.dropLast().map { UInt8(bitPattern: $0) }, as: UTF8.self)
      try Data(pending.contents).write(to: URL(fileURLWithPath: path))
    }
    pendingRestores = []
    try? FileManager.default.removeItem(at: journalDirectory)
  }

  /// Like `restore`, but never leaves an instrumented file behind silently.
  func restoreOrExit() {
    do {
      try restore()
    } catch {
      FileHandle.standardError.write(Data("""
        fatal error: cannot restore the original source files: \(error)
        The original contents are saved in \(journalDirectory.path)

        """.utf8))
      exit(2)
    }
  }
}

private struct PendingRestore {
  let path: [CChar]
  let contents: [UInt8]
}

nonisolated(unsafe) private var pendingRestores: [PendingRestore] = []

/// False with --keep-instrumented-sources.
nonisolated(unsafe) private var restoreOnInterrupt = true

/// Called from the signal handler, therefore only uses plain system calls.
private func restorePendingFiles() -> Bool {
  var restored = false
  for pending in pendingRestores {
    let fd = pending.path.withUnsafeBufferPointer { open($0.baseAddress!, O_WRONLY | O_TRUNC) }
    if fd < 0 {
      continue
    }
    _ = pending.contents.withUnsafeBufferPointer { write(fd, $0.baseAddress, $0.count) }
    close(fd)
    restored = true
  }
  // Leave the journal: it's harmless because it contains the original contents.
  return restored
}
