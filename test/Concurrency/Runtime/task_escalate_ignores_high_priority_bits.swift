// RUN: %empty-directory(%t)
// RUN: %target-build-swift %s -parse-as-library -O %import-libdispatch -import-objc-header %S/Inputs/task_escalate_raw_priority.h -o %t/task_escalate_high_bits
// RUN: %target-codesign %t/task_escalate_high_bits
// RUN: %target-run %t/task_escalate_high_bits | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: libdispatch
// REQUIRES: concurrency_runtime
// UNSUPPORTED: back_deployment_runtime
// UNSUPPORTED: back_deploy_concurrency
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: freestanding
// UNSUPPORTED: single_threaded_concurrency

// Check that swift_task_escalate ignores bits above the low byte of the
// priority instead of merging them into the task's status flags.

import Dispatch

final class ContinuationBox: @unchecked Sendable {
  var continuation: CheckedContinuation<Void, Never>?
  let stored = DispatchSemaphore(value: 0)
}

@main struct Main {
  static func main() async {
    let box = ContinuationBox()
    let task = Task(priority: .low) {
      await withTaskCancellationHandler {
        await withCheckedContinuation { continuation in
          box.continuation = continuation
          box.stored.signal()
        }
      } onCancel: {}
      return Task.currentPriority
    }

    await withCheckedContinuation { (c: CheckedContinuation<Void, Never>) in
      DispatchQueue.global().async {
        box.stored.wait()
        c.resume()
      }
    }
    try? await Task.sleep(for: .milliseconds(200))

    let rawTask = unsafeBitCast(task, to: UnsafeMutableRawPointer.self)
    let highBits = 0xC00
    _ = escalateWithRawPriority(rawTask, highBits | Int(TaskPriority.high.rawValue))

    box.continuation!.resume()
    let priority = await task.value

    // CHECK: priority: high
    print("priority: \(priority == .high ? "high" : "\(priority.rawValue)")")
    // CHECK: done
    print("done")
  }
}
