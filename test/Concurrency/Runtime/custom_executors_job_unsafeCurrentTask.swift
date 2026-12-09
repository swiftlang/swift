// RUN: %target-run-simple-swift( -target %target-swift-6.4-abi-triple %import-libdispatch -parse-as-library) | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: executable_test

// UNSUPPORTED: freestanding

// UNSUPPORTED: back_deployment_runtime
// UNSUPPORTED: use_os_stdlib
// REQUIRES: concurrency_runtime
// REQUIRES: stdlib_6_5_runtime
// REQUIRES: synchronization

// SE-0469: UnsafeCurrentTask access from ExecutorJob and UnownedJob

import Synchronization

#if canImport(Darwin)
import Darwin
#elseif canImport(Glibc)
import Glibc
#elseif canImport(Android)
import Android
#elseif canImport(CRT)
import CRT
#endif

let lastEnqueuedTask = Mutex<UnsafeCurrentTask?>(nil)

@available(SwiftStdlib 6.5, *)
final class ExecutorJobExecutor: SerialExecutor {
  public func enqueue(_ job: consuming ExecutorJob) {
    let task = job.unsafeCurrentTask
    lastEnqueuedTask.withLock { $0 = task }
    print("ExecutorJob enqueue, task: \(task != nil), name: \(task?.name ?? "<no-name>")")
    job.runSynchronously(on: self.asUnownedSerialExecutor())
  }
}

@available(SwiftStdlib 6.5, *)
final class UnownedJobExecutor: SerialExecutor {
  public func enqueue(_ job: UnownedJob) {
    let task = job.unsafeCurrentTask
    lastEnqueuedTask.withLock { $0 = task }
    print("UnownedJob enqueue, task: \(task != nil), name: \(task?.name ?? "<no-name>")")
    job.runSynchronously(on: self.asUnownedSerialExecutor())
  }
}

actor Custom {
  let executor: any SerialExecutor

  nonisolated var unownedExecutor: UnownedSerialExecutor {
    executor.asUnownedSerialExecutor()
  }

  init(executor: some SerialExecutor) {
    self.executor = executor
  }

  func check() {
    withUnsafeCurrentTask { current in
      let same = lastEnqueuedTask.withLock { $0 == current }
      print("same task: \(same)")
    }
  }
}

@available(SwiftStdlib 6.5, *)
@main struct Main {
  static func main() async {
    for executor in [ExecutorJobExecutor() as any SerialExecutor, UnownedJobExecutor()] {
      let actor = Custom(executor: executor)

      await Task(name: "Caplin") {
        await actor.check()
      }.value

      await Task {
        await actor.check()
      }.value
    }

    // Stdout is a pipe, so it is fully buffered; flush explicitly rather than
    // relying on the exit-time flush, which may have lost all output once
    // on Windows CI (rdar://194388797).
    fflush(stdout)

    // CHECK: ExecutorJob enqueue, task: true, name: Caplin
    // CHECK-NEXT: same task: true
    // CHECK: ExecutorJob enqueue, task: true, name: <no-name>
    // CHECK-NEXT: same task: true

    // CHECK: UnownedJob enqueue, task: true, name: Caplin
    // CHECK-NEXT: same task: true
    // CHECK: UnownedJob enqueue, task: true, name: <no-name>
    // CHECK-NEXT: same task: true
  }
}
