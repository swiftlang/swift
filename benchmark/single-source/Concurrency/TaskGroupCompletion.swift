//===--- TaskGroupCompletion.swift ----------------------------------------===//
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

// Measure how quickly a task group gathers the completions of many child
// tasks that complete (almost) immediately.
//
// All child tasks of a group complete into their group concurrently, while
// the owning task of the group drains the completed results. These benchmarks
// stress that hand-off between many completing children and the single task
// waiting on the group:
//
//   - Accumulating: results are gathered with `next()` / `for await`, or are
//     left for `waitForAll()` to drain
//   - Discarding: results are dropped as children complete, the owner only
//     waits for all children to complete
//   - Discarding, throwing: every child fails, or the first failure cancels
//     all of its (suspended) siblings, which then fail as well

import TestsUtils

let childCount = 5_000

public var benchmarks: [BenchmarkInfo] {
  var b: [BenchmarkInfo] = [
    BenchmarkInfo(name: "TaskGroupCompletion.Next.Int",
                  runFunction: run_Next_Int, tags: [.concurrency]),
    BenchmarkInfo(name: "TaskGroupCompletion.Next.Void",
                  runFunction: run_Next_Void, tags: [.concurrency]),
    BenchmarkInfo(name: "TaskGroupCompletion.Next.String",
                  runFunction: run_Next_String, tags: [.concurrency]),
    BenchmarkInfo(name: "TaskGroupCompletion.Next.Throwing",
                  runFunction: run_Next_Throwing, tags: [.concurrency]),
    BenchmarkInfo(name: "TaskGroupCompletion.WaitForAll",
                  runFunction: run_WaitForAll, tags: [.concurrency]),
  ]
  if #available(macOS 14, iOS 17, tvOS 17, watchOS 10, *) {
    b += [
      BenchmarkInfo(name: "TaskGroupCompletion.Discarding",
                    runFunction: run_Discarding, tags: [.concurrency]),
      BenchmarkInfo(name: "TaskGroupCompletion.Discarding.AllFail",
                    runFunction: run_Discarding_AllFail, tags: [.concurrency]),
      BenchmarkInfo(name: "TaskGroupCompletion.Discarding.OneFails",
                    runFunction: run_Discarding_OneFails, tags: [.concurrency]),
    ]
  }
  return b
}

struct ChildError: Error {
  let value: Int
}

// ==== -----------------------------------------------------------------------
// MARK: Accumulating task groups

@inline(never)
public func run_Next_Int(n: Int) async {
  for _ in 0..<n {
    let sum = await withTaskGroup(of: Int.self) { group in
      for i in 0..<childCount {
        group.addTask { i }
      }
      var sum = 0
      for await value in group {
        sum &+= value
      }
      return sum
    }
    check(sum == (childCount - 1) * childCount / 2)
  }
}

@inline(never)
public func run_Next_Void(n: Int) async {
  for _ in 0..<n {
    let count = await withTaskGroup(of: Void.self) { group in
      for _ in 0..<childCount {
        group.addTask { }
      }
      var count = 0
      while let _ = await group.next() {
        count += 1
      }
      return count
    }
    check(count == childCount)
  }
}

// A non-trivial result type, which has to be copied out of the completed
// child task and released along with it
@inline(never)
public func run_Next_String(n: Int) async {
  let payload = String(repeating: "x", count: 64)
  for _ in 0..<n {
    let count = await withTaskGroup(of: String.self) { group in
      for _ in 0..<childCount {
        group.addTask { payload }
      }
      var count = 0
      for await value in group {
        count &+= value.utf8.count
      }
      return count
    }
    check(count == childCount * 64)
  }
}

// Half of the children fail, the owner consumes all results and errors
@inline(never)
public func run_Next_Throwing(n: Int) async {
  for _ in 0..<n {
    let failures = await withThrowingTaskGroup(of: Int.self) { group in
      for i in 0..<childCount {
        group.addTask {
          if i % 2 == 0 { throw ChildError(value: i) }
          return i
        }
      }
      var failures = 0
      while true {
        do {
          guard let _ = try await group.next() else { break }
        } catch {
          failures += 1
        }
      }
      return failures
    }
    check(failures == childCount / 2)
  }
}

// The owner never consumes the results, the group drains them when it waits
// for all of its children before returning
@inline(never)
public func run_WaitForAll(n: Int) async {
  for _ in 0..<n {
    await withTaskGroup(of: Int.self) { group in
      for i in 0..<childCount {
        group.addTask { i }
      }
      await group.waitForAll()
      check(group.isEmpty)
    }
  }
}

// ==== -----------------------------------------------------------------------
// MARK: Discarding task groups

@available(macOS 14, iOS 17, tvOS 17, watchOS 10, *)
@inline(never)
public func run_Discarding(n: Int) async {
  for _ in 0..<n {
    await withDiscardingTaskGroup { group in
      for i in 0..<childCount {
        group.addTask { blackHole(i) }
      }
    }
  }
}

// Every child fails immediately; only the first error is thrown out of the
// group, all others have to be discarded
@available(macOS 14, iOS 17, tvOS 17, watchOS 10, *)
@inline(never)
public func run_Discarding_AllFail(n: Int) async {
  for _ in 0..<n {
    do {
      try await withThrowingDiscardingTaskGroup { group in
        for i in 0..<childCount {
          // Children are added unconditionally, even if the group was
          // already cancelled by an earlier failure
          group.addTask { throw ChildError(value: i) }
        }
      }
      check(false)
    } catch {
      check(error is ChildError)
    }
  }
}

// All children but the last suspend until they are cancelled; the last child
// fails, which cancels the group and thus all the suspended siblings, which
// then fail as well
@available(macOS 14, iOS 17, tvOS 17, watchOS 10, *)
@inline(never)
public func run_Discarding_OneFails(n: Int) async {
  for _ in 0..<n {
    do {
      try await withThrowingDiscardingTaskGroup { group in
        for _ in 0..<(childCount - 1) {
          group.addTask {
            try await Task.sleep(nanoseconds: 60 * 1_000_000_000)
          }
        }
        group.addTask { throw ChildError(value: -1) }
      }
      check(false)
    } catch {
      // The siblings only fail once they got cancelled by the failing child,
      // so the failing child's error is always the first error
      check((error as? ChildError)?.value == -1)
    }
  }
}
