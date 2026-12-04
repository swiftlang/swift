// RUN: %target-run-simple-swift(%import-libdispatch -parse-as-library)
// RUN: %target-run-simple-swift(%import-libdispatch -parse-as-library -strict-concurrency=complete -enable-upcoming-feature NonisolatedNonsendingByDefault)
// RUN: %target-run-simple-swift(-O %import-libdispatch -parse-as-library)
// REQUIRES: swift_feature_NonisolatedNonsendingByDefault

// REQUIRES: concurrency
// REQUIRES: executable_test
// REQUIRES: libdispatch

// UNSUPPORTED: freestanding
// UNSUPPORTED: back_deployment_runtime
// REQUIRES: concurrency_runtime

// A sleep gets storage for its scheduler from the task's allocator, which has
// to be freed in the reverse order to that in which it was allocated.  This
// tests that nothing that a sleeping task, or its callers, allocate before it,
// or while it is waiting, gets in the way, however the sleep ends and whatever
// else is going on, by sleeping in every context that we can think of, many
// times, and ending the sleeps in different ways at different times.  A build
// with assertions checks the order of the allocator.

import Dispatch
import StdlibUnittest

final class Counter: @unchecked Sendable {
  private let queue = DispatchQueue(label: "Counter")
  private var _value = 0
  var value: Int { queue.sync { _value } }
  func increment() { queue.sync { _value += 1 } }
}

/// A simple, deterministic generator, so that a failure can be reproduced.
struct Generator: RandomNumberGenerator {
  var state: UInt64
  init(seed: UInt64) { state = seed &+ 0x9E3779B97F4A7C15 }
  mutating func next() -> UInt64 {
    state &+= 0x9E3779B97F4A7C15
    var z = state
    z = (z ^ (z >> 30)) &* 0xBF58476D1CE4E5B9
    z = (z ^ (z >> 27)) &* 0x94D049BB133111EB
    return z ^ (z >> 31)
  }
}

/// How a sleep ended.
enum Outcome { case completed, cancelled }

/// Sleep, and say how it ended.
@available(SwiftStdlib 6.5, *)
func sleepOutcome(
  for duration: Duration,
  clock: some Clock<Duration> = ContinuousClock()
) async -> Outcome {
  do {
    try await clock.sleep(for: duration)
    return .completed
  } catch is CancellationError {
    return .cancelled
  } catch {
    fatalError("unexpected error \(error)")
  }
}

/// A function that allocates in its own frame, before and after it sleeps, and
/// calls itself, so that the task's allocator has a number of frames on it when
/// the sleep happens, and has to get past them when it ends.
@available(SwiftStdlib 6.5, *)
func deepSleep(depth: Int, duration: Duration) async -> Outcome {
  // Local storage that lives across the call, which is allocated from the
  // task's allocator when it has to be (a dynamically-sized array, say).
  var local = [Int](repeating: depth, count: 1 + depth % 7)
  defer { local[0] = 0 }
  if depth == 0 {
    return await sleepOutcome(for: duration)
  }
  let outcome = await deepSleep(depth: depth - 1, duration: duration)
  local.append(depth)
  return outcome
}

@available(SwiftStdlib 6.5, *)
@main struct Main {
  static func main() async {
    let tests = TestSuite("sleep_stress")

    tests.test("Many sleeps that complete") {
      let counter = Counter()
      await withTaskGroup(of: Void.self) { group in
        for i in 0..<500 {
          group.addTask {
            let outcome = await sleepOutcome(
              for: .microseconds(100 + (i % 17) * 50))
            expectEqual(.completed, outcome)
            counter.increment()
          }
        }
      }
      expectEqual(500, counter.value)
    }

    tests.test("Sleeps cancelled at every point") {
      var generator = Generator(seed: 1)
      let counter = Counter()
      for _ in 0..<300 {
        let delay = Int.random(in: 0...400, using: &generator)
        let task = Task { () -> Outcome in
          await sleepOutcome(for: .milliseconds(10))
        }
        // Sometimes before the sleep starts, sometimes during, sometimes after
        // it has ended.
        if delay > 0 {
          usleep(UInt32(delay))
        }
        task.cancel()
        let outcome = await task.value
        // Either is fine, but it must always be one or the other.
        switch outcome {
        case .completed, .cancelled:
          counter.increment()
        }
      }
      expectEqual(300, counter.value)
    }

    tests.test("Cancelled before the sleep starts") {
      for _ in 0..<200 {
        let task = Task { () -> Outcome in
          // Wait for the cancellation, then sleep.
          while !Task.isCancelled { await Task.yield() }
          return await sleepOutcome(for: .seconds(3600))
        }
        task.cancel()
        expectEqual(.cancelled, await task.value)
      }
    }

    tests.test("Sleeps with the allocator in use around them") {
      var generator = Generator(seed: 2)
      await withTaskGroup(of: Void.self) { group in
        for i in 0..<300 {
          let depth = Int.random(in: 0...12, using: &generator)
          let duration = Int.random(in: 0...3, using: &generator)
          let cancelAfter = Int.random(in: 0...1000, using: &generator)
          group.addTask {
            let task = Task { () -> Outcome in
              await deepSleep(depth: depth,
                              duration: .milliseconds(duration))
            }
            if i % 2 == 0 {
              usleep(UInt32(cancelAfter))
              task.cancel()
            }
            _ = await task.value
          }
        }
      }
    }

    tests.test("Sleeps in a task that has child tasks and async lets") {
      var generator = Generator(seed: 3)
      for _ in 0..<150 {
        let cancelAfter = Int.random(in: 0...1500, using: &generator)
        let task = Task { () -> Int in
          // These are allocated from this task's allocator, before the sleep.
          async let a = sleepOutcome(for: .milliseconds(1))
          async let b = deepSleep(depth: 3, duration: .milliseconds(2))
          let first = await sleepOutcome(for: .milliseconds(1))
          async let c = sleepOutcome(for: .milliseconds(3))
          _ = await (first, a, b, c)
          // And a group, which allocates, and frees, in between.
          return await withTaskGroup(of: Outcome.self) { group in
            for _ in 0..<4 {
              group.addTask { await sleepOutcome(for: .milliseconds(1)) }
            }
            let own = await sleepOutcome(for: .milliseconds(1))
            var n = own == .completed ? 1 : 0
            for await outcome in group { n += outcome == .completed ? 1 : 0 }
            return n
          }
        }
        usleep(UInt32(cancelAfter))
        task.cancel()
        _ = await task.value
      }
    }

    tests.test("Sleeps under cancellation handlers and escalation") {
      var generator = Generator(seed: 4)
      let handlerRan = Counter()
      for _ in 0..<150 {
        let cancelAfter = Int.random(in: 0...1000, using: &generator)
        let escalateAfter = Int.random(in: 0...1000, using: &generator)
        let task = Task(priority: .low) { () -> Outcome in
          await withTaskCancellationHandler {
            await withTaskPriorityEscalationHandler {
              await deepSleep(depth: 4, duration: .milliseconds(5))
            } onPriorityEscalated: { _, _ in }
          } onCancel: {
            handlerRan.increment()
          }
        }
        let canceller = Task {
          usleep(UInt32(cancelAfter))
          task.cancel()
        }
        let escalator = Task {
          usleep(UInt32(escalateAfter))
          task.escalatePriority(to: .high)
        }
        _ = await task.value
        await canceller.value
        await escalator.value
      }
    }

    tests.test("Sleeps on both standard clocks, and by every route") {
      var generator = Generator(seed: 5)
      await withTaskGroup(of: Void.self) { group in
        for i in 0..<200 {
          let cancelAfter = Int.random(in: 0...800, using: &generator)
          group.addTask {
            let task = Task { () async throws -> Void in
              switch i % 5 {
              case 0:
                try await ContinuousClock().sleep(for: .milliseconds(2))
              case 1:
                try await SuspendingClock().sleep(for: .milliseconds(2))
              case 2:
                try await Task.sleep(for: .milliseconds(2))
              case 3:
                try await Task.sleep(nanoseconds: 2_000_000)
              default:
                try await Task.sleep(
                  until: .now + .milliseconds(2), clock: .continuous)
              }
            }
            usleep(UInt32(cancelAfter))
            task.cancel()
            _ = try? await task.value
          }
        }
      }
    }

    tests.test("Sleeps nested in sleeps' continuations") {
      // A task that sleeps, then immediately sleeps again from the point where
      // it resumed, as the allocator is being unwound, many times.
      var generator = Generator(seed: 6)
      for _ in 0..<50 {
        let cancelAfter = Int.random(in: 0...3000, using: &generator)
        let task = Task { () -> Int in
          var completed = 0
          for _ in 0..<40 {
            if await sleepOutcome(for: .microseconds(50)) == .completed {
              completed += 1
            }
          }
          return completed
        }
        usleep(UInt32(cancelAfter))
        task.cancel()
        let completed = await task.value
        expectTrue(completed >= 0)
      }
    }

    await runAllTestsAsync()
  }
}
