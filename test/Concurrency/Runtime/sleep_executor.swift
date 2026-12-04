// RUN: %target-run-simple-swift(%import-libdispatch -parse-as-library %S/Inputs/PendingJobs.swift)
// RUN: %target-run-simple-swift(%import-libdispatch -parse-as-library -strict-concurrency=complete -enable-upcoming-feature NonisolatedNonsendingByDefault %S/Inputs/PendingJobs.swift)
// REQUIRES: swift_feature_NonisolatedNonsendingByDefault

// REQUIRES: concurrency
// REQUIRES: executable_test
// REQUIRES: libdispatch

// rdar://106849189 move-only types should be supported in freestanding mode
// UNSUPPORTED: freestanding

// UNSUPPORTED: back_deployment_runtime
// REQUIRES: concurrency_runtime

import Dispatch
import StdlibUnittest
@_spi(ExperimentalScheduling) import _Concurrency

@available(SwiftStdlib 6.5, *)
actor MyActor {
  public func doSleep() async {
    try! await Task.sleep(for: .seconds(0.1))
  }
}

@available(SwiftStdlib 6.5, *)
final class TestExecutor: TaskExecutor, SchedulingExecutor, @unchecked Sendable {
  let pending = PendingJobs()

  var asScheduling: SchedulingExecutor? {
    return self
  }

  public func enqueue(_ _job: consuming ExecutorJob) {
    let job = UnownedJob(_job)
    DispatchQueue.main.async {
      job.runSynchronously(on: self.asUnownedTaskExecutor())
    }
  }

  public func scheduleContinuous(
    _ job: consuming ExecutorJob,
    at fireTime: SchedulingExecutorFireTime<ContinuousClock>,
    tolerance: Swift.Duration?
  ) -> ScheduledJobToken {
    return schedule(job, at: fireTime, tolerance: tolerance,
                    clock: ContinuousClock())
  }

  public func scheduleSuspending(
    _ job: consuming ExecutorJob,
    at fireTime: SchedulingExecutorFireTime<SuspendingClock>,
    tolerance: Swift.Duration?
  ) -> ScheduledJobToken {
    return schedule(job, at: fireTime, tolerance: tolerance,
                    clock: SuspendingClock())
  }

  public func schedule<C: Clock>(_ _job: consuming ExecutorJob,
                                 at fireTime: SchedulingExecutorFireTime<C>,
                                 tolerance: C.Duration?,
                                 clock: C) -> ScheduledJobToken {
    // Convert to `Swift.Duration`
    let duration = fireTime.asDuration(clock: clock) as! Swift.Duration

    // Now turn that into nanoseconds
    let (seconds, attoseconds) = duration.components
    let nanoseconds = attoseconds / 1_000_000_000

    // Get a Dispatch time
    let deadline = DispatchTime.now()
      + .seconds(Int(seconds))
      + .nanoseconds(Int(nanoseconds))

    let id = pending.add(UnownedJob(_job))
    DispatchQueue.main.asyncAfter(deadline: deadline) {
      if let job = self.pending.take(id) {
        job.runSynchronously(on: self.asUnownedTaskExecutor())
      }
    }

    return ScheduledJobToken(canceller: self, opaqueData: [Int(id), 0])
  }

  // We can't remove jobs from `asyncAfter`, but we can make its closure do
  // nothing, and give the job back.
  public func cancel(jobWithToken token: borrowing ScheduledJobToken)
    -> JobCancellationResult {
    guard let job = pending.take(UInt64(token.opaqueData[0])) else {
      return .cancelled
    }
    return .removed(ExecutorJob(job))
  }
}

@available(SwiftStdlib 6.5, *)
@main struct Main {
  static func main() async {
    let tests = TestSuite("sleep_executor")

    tests.test("Task.sleep on the main executor") {
      try! await Task.sleep(for: .seconds(0.1))
    }

    tests.test("Task.sleep on the global executor") {
      let task = Task.detached {
        try! await Task.sleep(for: .seconds(0.1))
      }

      await task.value
    }

    tests.test("Task.sleep on a custom executor") {
      let taskExecutor = TestExecutor()

      let task = Task(executorPreference: taskExecutor) {
        try! await Task.sleep(for: .seconds(0.1))
      }

      await task.value
    }

    tests.test("Task.sleep on an actor") {
      await MyActor().doSleep()
    }

    await runAllTestsAsync()
  }
}
