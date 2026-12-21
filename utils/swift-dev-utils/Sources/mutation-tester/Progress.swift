//===--- Progress.swift - Report the progress of testing mutations --------===//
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
import MutationTester

/// Reports the results of tested mutations.
///
/// In an interactive terminal a progress bar is shown (similar to lit) and only surviving mutations
/// are printed above the bar. Otherwise each result is printed on its own lines.
/// Not thread-safe: the caller must synchronize calls.
final class ProgressReporter {
  private let total: Int
  private let interactive: Bool
  private let start = Date()
  private var done = 0
  private var killed = 0
  private var survived = 0

  init(total: Int) {
    self.total = total
    self.interactive = isatty(STDOUT_FILENO) != 0 && ProcessInfo.processInfo.environment["TERM"] != "dumb"
    if interactive {
      drawBar()
    }
  }

  func report(_ result: MutationResult) {
    done += 1
    switch result.outcome {
      case .killed, .timedOut: killed += 1
      case .survived:          survived += 1
      case .notCompilable:     break
    }

    guard interactive else {
      output("[\(done)/\(total)] \(result.location): \(result.mutation.summary)\n" + outcomeDescription(result))
      return
    }
    if result.outcome == .survived {
      clearLine()
      output("SURVIVED: \(result.location): \(result.mutation.summary)  (--mutation \(result.mutation.id))")
    }
    drawBar()
  }

  /// Removes the progress bar and prints a final line.
  func finish() {
    if interactive {
      clearLine()
    }
    output(String(format: "tested %d mutations in %@: %d killed, %d survived",
                  done, formatDuration(Date().timeIntervalSince(start)), killed, survived))
  }

  private func outcomeDescription(_ result: MutationResult) -> String {
    switch result.outcome {
      case .killed:
        return "    -> killed" + (result.killedBy.isEmpty ? "" : " by \(result.killedBy.joined(separator: ", "))")
      case .timedOut:
        return "    -> killed (tests timed out)"
      case .survived:
        return "    -> SURVIVED: no test detects this bug"
      case .notCompilable:
        return "    -> does not compile"
    }
  }

  // MARK: - Terminal output

  private func drawBar() {
    let elapsed = Date().timeIntervalSince(start)
    var eta = ""
    if done > 0 && done < total {
      eta = "  ETA " + formatDuration(elapsed / Double(done) * Double(total - done))
    }
    // Pad the count, so that the bar doesn't change its size.
    let count = String(done)
    let prefix = "Testing: " + String(repeating: " ", count: String(total).count - count.count) + "\(count)/\(total) "
    let suffix = String(format: " %3d%%  killed: %d  survived: %d", total > 0 ? done * 100 / total : 100,
                        killed, survived) + eta
    let barWidth = max(10, terminalWidth() - prefix.count - suffix.count - 3)
    let filled = total > 0 ? barWidth * done / total : barWidth
    let bar = String(repeating: "=", count: filled) +
              (filled < barWidth ? ">" + String(repeating: " ", count: barWidth - filled - 1) : "")
    write("\r\u{1B}[K" + prefix + "[" + bar + "]" + suffix)
  }

  private func clearLine() {
    write("\r\u{1B}[K")
  }

  private func write(_ text: String) {
    FileHandle.standardOutput.write(Data(text.utf8))
  }

  private func terminalWidth() -> Int {
    var size = winsize()
    if ioctl(STDOUT_FILENO, UInt(TIOCGWINSZ), &size) == 0 && size.ws_col > 0 {
      return Int(size.ws_col)
    }
    return 80
  }
}

private func formatDuration(_ seconds: TimeInterval) -> String {
  let s = Int(seconds.rounded())
  if s >= 3600 {
    return String(format: "%d:%02d:%02d", s / 3600, (s / 60) % 60, s % 60)
  }
  return String(format: "%d:%02d", s / 60, s % 60)
}
