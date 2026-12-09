// RUN: %target-run-simple-swift( -target %target-swift-5.1-abi-triple -parse-as-library)
// RUN: %target-run-simple-swift( -target %target-swift-5.1-abi-triple -parse-as-library -strict-concurrency=complete -enable-upcoming-feature NonisolatedNonsendingByDefault)
// RUN: %if swift_feature_OnceFunctions %{ %empty-directory(%t) %}
// RUN: %if swift_feature_OnceFunctions %{ %target-build-swift -target %target-swift-5.1-abi-triple -parse-as-library %s %import-libdispatch -enable-experimental-feature OnceFunctions -D ONCE -o %t/a.once.out %}
// RUN: %if swift_feature_OnceFunctions %{ %target-codesign %t/a.once.out %}
// RUN: %if swift_feature_OnceFunctions %{ %target-run %t/a.once.out | %FileCheck %s --check-prefix=ONCE --dump-input=always %}
// REQUIRES: swift_feature_NonisolatedNonsendingByDefault

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: libdispatch
// UNSUPPORTED: freestanding

// rdar://76038845
// REQUIRES: concurrency_runtime
// UNSUPPORTED: back_deployment_runtime

enum SomeError: Error {
  case bad
}

@available(SwiftStdlib 5.1, *)
func test_Task_init() async -> Int {
  let condition = false

  let t1 = Task {
    return 5
  }

  let t2 = Task { () -> Int in
    if condition {
      throw SomeError.bad
    }

    return 7
  }

  return try! await t1.value + t2.value
}

@available(SwiftStdlib 5.1, *)
func test_Task_detached() async -> Int {
  let condition = false

  let t3 = Task.detached {
    return 9
  }

  let t4 = Task.detached { () -> Int in
    if condition {
      throw SomeError.bad
    }

    return 11
  }

  return try! await t3.value + t4.value
}

@available(SwiftStdlib 5.1, *)
@main struct Main {
  static func main() async {
    let result = await test_Task_init() + test_Task_detached()
    assert(result == 32)

    #if ONCE
    if #available(SwiftStdlib 6.2, *) {
      await test_Task_init_once()
      await test_Task_detached_once()
      await test_Task_init_name_once()
      await test_Task_detached_name_once()
      await test_Task_init_mainActor_once()
      await test_Task_init_throwing_once()
      await test_Task_init_executorPreference_once()
      await test_Task_detached_executorPreference_once()
    }
    #endif
  }
}

#if ONCE
import Dispatch

struct OnceToken: ~Copyable {
  let id: Int

  consuming func finish() {
    print("finish token \(id)")
  }

  deinit {
    print("deinit token \(id)")
  }
}

@available(SwiftStdlib 6.0, *)
final class OnceQueueExecutor: TaskExecutor {
  let queue = DispatchQueue(label: "once-queue")

  func enqueue(_ job: consuming ExecutorJob) {
    let unowned = UnownedJob(job)
    queue.async {
      unowned.runSynchronously(on: self.asUnownedTaskExecutor())
    }
  }
}

@available(SwiftStdlib 6.2, *)
@MainActor
func onMainActor(_ token: consuming OnceToken) {
  MainActor.preconditionIsolated()
  print("on main actor")
  token.finish()
}

@available(SwiftStdlib 6.2, *)
func test_Task_init_once() async {
  print("once: Task.init")
  let token1 = OnceToken(id: 1)
  await Task { token1.finish() }.value
  // ONCE: once: Task.init
  // ONCE-NEXT: finish token 1
  // ONCE-NEXT: deinit token 1
}

@available(SwiftStdlib 6.2, *)
func test_Task_detached_once() async {
  print("once: Task.detached")
  let token2 = OnceToken(id: 2)
  await Task.detached { token2.finish() }.value
  // ONCE: once: Task.detached
  // ONCE-NEXT: finish token 2
  // ONCE-NEXT: deinit token 2
}

@available(SwiftStdlib 6.2, *)
func test_Task_init_name_once() async {
  print("once: Task(name:)")
  let token3 = OnceToken(id: 3)
  await Task(name: "once-task") {
    print("name: \(Task.name ?? "<none>")")
    token3.finish()
  }.value
  // ONCE: once: Task(name:)
  // ONCE-NEXT: name: once-task
  // ONCE-NEXT: finish token 3
  // ONCE-NEXT: deinit token 3
}

@available(SwiftStdlib 6.2, *)
func test_Task_detached_name_once() async {
  print("once: Task.detached(name:)")
  let token4 = OnceToken(id: 4)
  await Task.detached(name: "once-detached") {
    print("name: \(Task.name ?? "<none>")")
    token4.finish()
  }.value
  // ONCE: once: Task.detached(name:)
  // ONCE-NEXT: name: once-detached
  // ONCE-NEXT: finish token 4
  // ONCE-NEXT: deinit token 4
}

@available(SwiftStdlib 6.2, *)
func test_Task_init_mainActor_once() async {
  print("once: @MainActor")
  let token5 = OnceToken(id: 5)
  await Task { @MainActor in onMainActor(token5) }.value
  // ONCE: once: @MainActor
  // ONCE-NEXT: on main actor
  // ONCE-NEXT: finish token 5
  // ONCE-NEXT: deinit token 5
}

@available(SwiftStdlib 6.2, *)
func test_Task_init_throwing_once() async {
  print("once: throwing")
  let token6 = OnceToken(id: 6)
  do {
    _ = try await Task { () throws -> Int in
      token6.finish()
      throw SomeError.bad
    }.value
  } catch {
    print("caught: \(error)")
  }
  // ONCE: once: throwing
  // ONCE-NEXT: finish token 6
  // ONCE-NEXT: deinit token 6
  // ONCE-NEXT: caught: bad
}

@available(SwiftStdlib 6.2, *)
func test_Task_init_executorPreference_once() async {
  let executor = OnceQueueExecutor()

  print("once: Task(executorPreference:)")
  let token7 = OnceToken(id: 7)
  await Task(executorPreference: executor) {
    dispatchPrecondition(condition: .onQueue(executor.queue))
    token7.finish()
  }.value
  // ONCE: once: Task(executorPreference:)
  // ONCE-NEXT: finish token 7
  // ONCE-NEXT: deinit token 7
}

@available(SwiftStdlib 6.2, *)
func test_Task_detached_executorPreference_once() async {
  let executor = OnceQueueExecutor()

  print("once: Task.detached(executorPreference:)")
  let token8 = OnceToken(id: 8)
  let value = try! await Task.detached(executorPreference: executor) { () throws -> Int in
    dispatchPrecondition(condition: .onQueue(executor.queue))
    token8.finish()
    return 8
  }.value
  print("value: \(value)")
  // ONCE: once: Task.detached(executorPreference:)
  // ONCE-NEXT: finish token 8
  // ONCE-NEXT: deinit token 8
  // ONCE-NEXT: value: 8
}
#endif
