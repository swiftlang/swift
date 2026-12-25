// RUN: %target-run-simple-swift( -Xfrontend -disable-availability-checking -parse-as-library) | %FileCheck %s --dump-input=always
// REQUIRES: concurrency
// REQUIRES: executable_test
// REQUIRES: concurrency_runtime
// REQUIRES: synchronization
// UNSUPPORTED: back_deployment_runtime
// UNSUPPORTED: freestanding
// FIXME: enable discarding taskgroup on windows; rdar://104762037
// UNSUPPORTED: OS=windows-msvc

// Many child tasks of a discarding task group failing concurrently: exactly
// one error is thrown out of the group (the first child error, or the error
// thrown by the group's body), and all the other errors are released.

import Synchronization

let liveErrors = Atomic<Int>(0)

final class ChildError: Error {
  let id: Int
  init(_ id: Int) {
    self.id = id
    liveErrors.add(1, ordering: .relaxed)
  }
  deinit {
    liveErrors.subtract(1, ordering: .relaxed)
  }
}

// Child tasks release their errors as they are destroyed, which may happen
// slightly after the group has observed their completion, so give them some
// time to do so
func checkNoLiveErrors(_ test: String) async {
  let clock = ContinuousClock()
  let deadline = clock.now + .seconds(30)
  while liveErrors.load(ordering: .relaxed) != 0 {
    if clock.now > deadline {
      fatalError("\(test): \(liveErrors.load(ordering: .relaxed)) errors were leaked")
    }
    await Task.yield()
  }
}

let childCount = 2_000
let iterations = 50

@main struct Main {
  static func main() async {
    // All children fail immediately, concurrently storing their errors
    for _ in 0..<iterations {
      do {
        try await withThrowingDiscardingTaskGroup { group in
          for i in 0..<childCount {
            group.addTask { throw ChildError(i) }
          }
        }
        fatalError("expected an error")
      } catch let error as ChildError {
        precondition((0..<childCount).contains(error.id))
      } catch {
        fatalError("unexpected error: \(error)")
      }
      await checkNoLiveErrors("all children fail")
    }
    print("all children fail") // CHECK: all children fail

    // The body throws while its children are failing concurrently; the body
    // error always wins
    for _ in 0..<iterations {
      do {
        try await withThrowingDiscardingTaskGroup { group in
          for i in 0..<childCount {
            group.addTask { throw ChildError(i) }
          }
          throw ChildError(-1)
        }
        fatalError("expected an error")
      } catch let error as ChildError {
        precondition(error.id == -1, "body error must win, got \(error.id)")
      } catch {
        fatalError("unexpected error: \(error)")
      }
      await checkNoLiveErrors("body error wins")
    }
    print("body error wins") // CHECK: body error wins

    // All children have failed before the body returns, so the group is
    // already empty when it starts waiting for its children
    for _ in 0..<iterations {
      do {
        try await withThrowingDiscardingTaskGroup { group in
          let completed = Atomic<Int>(0)
          for i in 0..<100 {
            group.addTask {
              defer { completed.add(1, ordering: .releasing) }
              throw ChildError(i)
            }
          }
          // Most of the time, the group has seen the completion of all
          // children by the time we're done waiting here
          while completed.load(ordering: .acquiring) < 100 {
            await Task.yield()
          }
        }
        fatalError("expected an error")
      } catch let error as ChildError {
        precondition((0..<100).contains(error.id))
      } catch {
        fatalError("unexpected error: \(error)")
      }
      await checkNoLiveErrors("failed before waiting")
    }
    print("failed before waiting") // CHECK: failed before waiting

    // A single child fails, cancelling all of its suspended siblings, which
    // then fail as well; the first error is the one thrown out of the group
    for _ in 0..<iterations {
      do {
        try await withThrowingDiscardingTaskGroup { group in
          for i in 0..<childCount {
            group.addTask {
              do {
                try await Task.sleep(nanoseconds: 60 * 1_000_000_000)
              } catch {
                throw ChildError(i)
              }
            }
          }
          group.addTask { throw ChildError(-1) }
        }
        fatalError("expected an error")
      } catch let error as ChildError {
        precondition(error.id == -1, "first error must win, got \(error.id)")
      } catch {
        fatalError("unexpected error: \(error)")
      }
      await checkNoLiveErrors("one child fails")
    }
    print("one child fails") // CHECK: one child fails

    // Children succeed, nothing to throw
    for _ in 0..<iterations {
      try! await withThrowingDiscardingTaskGroup { group in
        for _ in 0..<childCount {
          group.addTask { }
        }
      }
    }
    print("all children succeed") // CHECK: all children succeed
  }
}
