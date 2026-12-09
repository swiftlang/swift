// RUN: %target-run-simple-swift(-parse-as-library -target %target-swift-6.1-abi-triple -enable-experimental-feature OnceFunctions -enable-builtin-module %import-libdispatch) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -parse-as-library -target %target-swift-6.1-abi-triple -enable-experimental-feature OnceFunctions -enable-builtin-module %import-libdispatch) | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: executable_test
// REQUIRES: concurrency_runtime
// REQUIRES: libdispatch
// REQUIRES: swift_feature_OnceFunctions

// UNSUPPORTED: back_deployment_runtime
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: freestanding

// A task created with 'Builtin.createOnceTask' or
// 'Builtin.createOnceDiscardingTask' consumes its '@once' operation by calling
// it: the context must be destroyed exactly once, by the called function, and
// not additionally released by the runtime (Task_IsTaskFunctionConsumed).

import Builtin
import Dispatch
@_spi(Concurrency) import _Concurrency

struct Token: ~Copyable {
  let id: Int
  deinit { print("deinit token \(id)") }

  consuming func finish() {
    print("finish token \(id)")
  }
}

final class Box: @unchecked Sendable {
  let id: Int
  init(id: Int) { self.id = id }
  deinit { print("deinit box \(id)") }
}

let discardingFlags = _taskCreateFlags(
  priority: nil,
  isChildTask: false,
  copyTaskLocals: true,
  inheritContext: false,
  enqueueJob: true,
  addPendingGroupTaskUnconditionally: false,
  isDiscardingTask: true,
  isSynchronousStart: false,
  hasSynchronousOperation: false)

let valueFlags = _taskCreateFlags(
  priority: nil,
  isChildTask: false,
  copyTaskLocals: true,
  inheritContext: false,
  enqueueJob: true,
  addPendingGroupTaskUnconditionally: false,
  isDiscardingTask: false,
  isSynchronousStart: false,
  hasSynchronousOperation: false)

@available(SwiftStdlib 6.1, *)
func launchDiscarding(
  _ operation: consuming sending @escaping @once () async throws -> Void
) {
  _ = Builtin.createOnceDiscardingTask(
    flags: discardingFlags,
    operation: operation)
}

@available(SwiftStdlib 6.1, *)
func launchValue(
  _ operation: consuming sending @escaping @once () async throws -> Int
) {
  _ = Builtin.createOnceTask(
    flags: valueFlags,
    operation: operation)
}

// The fallback that the task creation APIs use on runtimes older than 6.1,
// which ignore the consumed task function flag: a copy of
// `_onceOperationForOlderRuntimes` and `_takeOnceOperation` in _Concurrency
// (those can't be called from here), which wraps the `@once` operation in an
// ordinary function that calls it exactly once.

@_transparent
func _takeOnceOperation<Success>(
  _ slot: inout @callable(once) () async throws -> Success
) -> @callable(once) () async throws -> Success {
  let operation = consume slot
  // This doesn't switch to the generic executor, which would add a hop to the
  // code of every client that creates a task, for something that never runs
  @_unsafeInheritExecutor
  func _unsafeInheritExecutor_taken() async throws -> Success {
    fatalError("A task operation must run only once")
  }
  slot = _unsafeInheritExecutor_taken
  return operation
}

func _onceOperationForOlderRuntimes<Success>(
  _ operation: consuming sending @escaping @once () async throws -> Success
) -> () async throws -> Success {
  return withoutActuallyDeiniting(operation) { operation in
    var slot: @callable(once) () async throws -> Success = operation
    @_unsafeInheritExecutor
    func _unsafeInheritExecutor_runOnceOperation() async throws -> Success {
      try await _takeOnceOperation(&slot)()
    }
    return _unsafeInheritExecutor_runOnceOperation
  }
}

@available(SwiftStdlib 6.1, *)
func launchOnOlderRuntime(
  _ operation: consuming sending @escaping @once () async throws -> Void
) {
  let wrapped = _onceOperationForOlderRuntimes(operation)
  _ = Builtin.createTask(flags: valueFlags, operation: wrapped)
}

@available(SwiftStdlib 6.1, *)
@main struct Main {
  static func main() async {
    // A discarding task whose operation consumes a noncopyable capture
    await withCheckedContinuation { (continuation: CheckedContinuation<Void, Never>) in
      let token = Token(id: 1)
      launchDiscarding {
        print("discarding task running")
        token.finish()
        continuation.resume()
      }
    }
    // CHECK: discarding task running
    // CHECK-NEXT: finish token 1
    // CHECK-NEXT: deinit token 1

    // A task producing a value whose operation consumes a noncopyable capture
    await withCheckedContinuation { (continuation: CheckedContinuation<Void, Never>) in
      let token = Token(id: 2)
      launchValue {
        print("value task running")
        token.finish()
        continuation.resume()
        return 42
      }
    }
    // CHECK: value task running
    // CHECK-NEXT: finish token 2
    // CHECK-NEXT: deinit token 2

    // A class capture is released exactly once, when the operation is destroyed
    await withCheckedContinuation { (continuation: CheckedContinuation<Void, Never>) in
      let box = Box(id: 3)
      launchDiscarding {
        print("box task running \(box.id)")
        continuation.resume()
      }
    }
    // CHECK: box task running 3

    // Let the task finish destroying its operation
    try? await Task.sleep(nanoseconds: 200_000_000)
    // CHECK: deinit box 3

    // A throwing operation consumes its capture even when it throws
    struct Boom: Error {}
    await withCheckedContinuation { (continuation: CheckedContinuation<Void, Never>) in
      let token = Token(id: 4)
      launchDiscarding {
        token.finish()
        continuation.resume()
        throw Boom()
      }
    }
    // CHECK: finish token 4
    // CHECK-NEXT: deinit token 4

    // The fallback for older runtimes calls the operation once and destroys
    // what it captured once, like a task that consumes its function does
    await withCheckedContinuation { (continuation: CheckedContinuation<Void, Never>) in
      let token = Token(id: 5)
      launchOnOlderRuntime {
        print("fallback task running")
        token.finish()
        continuation.resume()
      }
    }
    // CHECK: fallback task running
    // CHECK-NEXT: finish token 5
    // CHECK-NEXT: deinit token 5

    // An operation on the main actor still runs there
    await withCheckedContinuation { (continuation: CheckedContinuation<Void, Never>) in
      let token = Token(id: 6)
      launchOnOlderRuntime { @MainActor in
        MainActor.preconditionIsolated()
        print("fallback main actor task running")
        token.finish()
        continuation.resume()
      }
    }
    // CHECK: fallback main actor task running
    // CHECK-NEXT: finish token 6
    // CHECK-NEXT: deinit token 6

    try? await Task.sleep(nanoseconds: 100_000_000)
    print("done")
    // CHECK: done
  }
}
