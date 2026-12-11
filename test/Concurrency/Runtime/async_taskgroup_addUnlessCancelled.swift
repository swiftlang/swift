// RUN: %target-run-simple-swift( -target %target-swift-5.1-abi-triple -parse-as-library) | %FileCheck %s
// RUN: %target-run-simple-swift( -target %target-swift-5.1-abi-triple -parse-as-library -strict-concurrency=complete -enable-upcoming-feature NonisolatedNonsendingByDefault)  | %FileCheck %s
// RUN: %if swift_feature_OnceFunctions && libdispatch %{ %empty-directory(%t) %}
// RUN: %if swift_feature_OnceFunctions && libdispatch %{ %target-build-swift -target %target-swift-5.1-abi-triple -parse-as-library %s %import-libdispatch -swift-version 6 -enable-experimental-feature OnceFunctions -D ONCE -o %t/a.once.out %}
// RUN: %if swift_feature_OnceFunctions && libdispatch %{ %target-codesign %t/a.once.out %}
// RUN: %if swift_feature_OnceFunctions && libdispatch %{ %target-run %t/a.once.out | %FileCheck %s --check-prefixes=CHECK,ONCE --dump-input=always %}
// REQUIRES: swift_feature_NonisolatedNonsendingByDefault

// REQUIRES: executable_test
// REQUIRES: concurrency

// REQUIRES: concurrency_runtime
// UNSUPPORTED: back_deployment_runtime

@available(SwiftStdlib 6.0, *)
func test_withTaskGroup_addUnlessCancelled() async throws {
  let task = Task {
    await withTaskGroup(of: Void.self) { group in
      print("Inner: Sleep...")
      try? await Task.sleep(for: .seconds(60)) // we'll never actually wait 10 seconds, as this will be woken up by cancel
      print("Inner: Task.isCancelled: \(Task.isCancelled)")

      let added = group.addTaskUnlessCancelled {
        print("Added Task! Child Task.isCancelled: \(Task.isCancelled)")
      }
      print("Inner: Task added = \(added)")  // CHECK: Inner: Task added = false
    }
  }

  print("Outer: Cancel!")
  task.cancel()
  print("Outer: Cancelled")

  await task.value
}

@available(SwiftStdlib 6.0, *)
func test_withDiscardingTaskGroup_addUnlessCancelled() async throws {
  let task = Task {
    await withDiscardingTaskGroup { group in
      print("Inner: Sleep...")
      try? await Task.sleep(for: .seconds(60)) // we'll never actually wait 10 seconds, as this will be woken up by cancel
      print("Inner: Task.isCancelled: \(Task.isCancelled)")

      let added = group.addTaskUnlessCancelled {
        print("Added Task! Child Task.isCancelled: \(Task.isCancelled)")
      }
      print("Inner: Task added = \(added)")  // CHECK: Inner: Task added = false
    }
  }

  print("Outer: Cancel!")
  task.cancel()
  print("Outer: Cancelled")

  await task.value
}

@available(SwiftStdlib 6.0, *)
@main struct Main {
  static func main() async {
    try! await test_withTaskGroup_addUnlessCancelled()
    try! await test_withDiscardingTaskGroup_addUnlessCancelled()
    #if ONCE
    await test_once_all()
    #endif
  }
}

#if ONCE
import Dispatch

// With OnceFunctions the operation of `addTask` is a `@once` function, and that
// of `addTaskUnlessCancelled` a `@callable(once)` function, since it is dropped
// if the group doesn't accept the task, so it can consume what it captures.

struct OnceToken: ~Copyable {
  let id: Int

  consuming func finish() {
    print("finish token \(id)")
  }

  deinit {
    print("deinit token \(id)")
  }
}

final class OnceObject: Sendable {
  let id: Int
  init(id: Int) { self.id = id }
  deinit { print("deinit object \(id)") }
}

struct OnceError: Error {}

@available(SwiftStdlib 6.0, *)
final class OnceQueueExecutor: TaskExecutor, @unchecked Sendable {
  let queue = DispatchQueue(label: "once-queue-executor")

  func enqueue(_ job: consuming ExecutorJob) {
    let job = UnownedJob(job)
    queue.async {
      job.runSynchronously(on: self.asUnownedTaskExecutor())
    }
  }
}

@available(SwiftStdlib 6.0, *)
func test_once_withTaskGroup() async {
  print("once: TaskGroup")
  await withTaskGroup(of: Void.self) { group in
    let token1 = OnceToken(id: 1)
    group.addTask { token1.finish() }
    await group.next()
    let token2 = OnceToken(id: 2)
    let added = group.addTaskUnlessCancelled { token2.finish() }
    await group.next()
    print("added: \(added)")
  }
  // ONCE: once: TaskGroup
  // ONCE-NEXT: finish token 1
  // ONCE-NEXT: deinit token 1
  // ONCE-NEXT: finish token 2
  // ONCE-NEXT: deinit token 2
  // ONCE-NEXT: added: true
}

@available(SwiftStdlib 6.0, *)
func test_once_withThrowingTaskGroup() async {
  print("once: ThrowingTaskGroup")
  try! await withThrowingTaskGroup(of: Int.self) { group in
    let token3 = OnceToken(id: 3)
    group.addTask {
      let id = token3.id
      token3.finish()
      return id
    }
    print("result: \(try! await group.next()!)")
    let token4 = OnceToken(id: 4)
    let added = group.addTaskUnlessCancelled {
      token4.finish()
      throw OnceError()
    }
    do {
      _ = try await group.next()
    } catch {
      print("caught: \(error)")
    }
    print("added: \(added)")
  }
  // ONCE: once: ThrowingTaskGroup
  // ONCE-NEXT: finish token 3
  // ONCE-NEXT: deinit token 3
  // ONCE-NEXT: result: 3
  // ONCE-NEXT: finish token 4
  // ONCE-NEXT: deinit token 4
  // ONCE-NEXT: caught: OnceError()
  // ONCE-NEXT: added: true
}

@available(SwiftStdlib 6.0, *)
func test_once_withDiscardingTaskGroup() async {
  print("once: DiscardingTaskGroup")
  await withDiscardingTaskGroup { group in
    let token5 = OnceToken(id: 5)
    group.addTask { token5.finish() }
  }
  await withDiscardingTaskGroup { group in
    let token6 = OnceToken(id: 6)
    let added = group.addTaskUnlessCancelled { token6.finish() }
    print("added: \(added)")
  }
  // ONCE: once: DiscardingTaskGroup
  // ONCE-NEXT: finish token 5
  // ONCE-NEXT: deinit token 5
  // ONCE-DAG: finish token 6
  // ONCE-DAG: deinit token 6
  // ONCE-DAG: added: true
}

@available(SwiftStdlib 6.0, *)
func test_once_withThrowingDiscardingTaskGroup() async {
  print("once: ThrowingDiscardingTaskGroup")
  try! await withThrowingDiscardingTaskGroup { group in
    let token7 = OnceToken(id: 7)
    group.addTask { token7.finish() }
  }
  try! await withThrowingDiscardingTaskGroup { group in
    let token8 = OnceToken(id: 8)
    let added = group.addTaskUnlessCancelled { token8.finish() }
    print("added: \(added)")
  }
  // ONCE: once: ThrowingDiscardingTaskGroup
  // ONCE-NEXT: finish token 7
  // ONCE-NEXT: deinit token 7
  // ONCE-DAG: finish token 8
  // ONCE-DAG: deinit token 8
  // ONCE-DAG: added: true
}

@available(SwiftStdlib 6.0, *)
func test_once_cancelledGroups() async {
  // The operation of a cancelled group is dropped, which destroys what it
  // captured exactly once, without running it.
  print("once: cancelled groups")
  await withTaskGroup(of: Void.self) { group in
    group.cancelAll()
    let token9 = OnceToken(id: 9)
    let added = group.addTaskUnlessCancelled { token9.finish() }
    print("added: \(added)")
  }
  try! await withThrowingDiscardingTaskGroup { group in
    group.cancelAll()
    let token10 = OnceToken(id: 10)
    let added = group.addTaskUnlessCancelled { token10.finish() }
    print("added: \(added)")
  }
  // ONCE: once: cancelled groups
  // ONCE-NEXT: deinit token 9
  // ONCE-NEXT: added: false
  // ONCE-NEXT: deinit token 10
  // ONCE-NEXT: added: false
}

@available(SwiftStdlib 6.0, *)
func test_once_classCapture() async {
  // A captured object is released exactly once, also by a dropped operation
  print("once: class capture")
  await withTaskGroup(of: Int.self) { group in
    let object1 = OnceObject(id: 1)
    group.addTask { [object1] in object1.id }
    print("result: \(await group.next()!)")
  }
  await withDiscardingTaskGroup { group in
    group.cancelAll()
    let object2 = OnceObject(id: 2)
    let added = group.addTaskUnlessCancelled { [object2] in print("unexpected \(object2.id)") }
    print("added: \(added)")
  }
  print("once: class capture done")
  // ONCE: once: class capture
  // ONCE-DAG: result: 1
  // ONCE-DAG: deinit object 1
  // ONCE-DAG: added: false
  // ONCE-DAG: deinit object 2
  // ONCE-NOT: deinit object
  // ONCE: once: class capture done
}

@available(SwiftStdlib 6.0, *)
func test_once_mainActor() async {
  print("once: main actor")
  await withTaskGroup(of: Void.self) { group in
    let token15 = OnceToken(id: 15)
    group.addTask { @MainActor in
      MainActor.preconditionIsolated()
      token15.finish()
    }
  }
  // ONCE: once: main actor
  // ONCE-NEXT: finish token 15
  // ONCE-NEXT: deinit token 15
  // ONCE-NOT: finish token
}

@available(SwiftStdlib 6.0, *)
func test_once_all() async {
  await test_once_withTaskGroup()
  await test_once_withThrowingTaskGroup()
  await test_once_withDiscardingTaskGroup()
  await test_once_withThrowingDiscardingTaskGroup()
  await test_once_cancelledGroups()
  await test_once_classCapture()
  await test_once_mainActor()

  if #available(SwiftStdlib 6.2, *) {
    await test_once_nameAndExecutorPreference()
  } else {
    fatalError("Task.name requires Swift 6.2")
  }
}

@available(SwiftStdlib 6.2, *)
func test_once_nameAndExecutorPreference() async {
  print("once: name and executor preference")
  let executor = OnceQueueExecutor()
  await withTaskGroup(of: Void.self) { group in
    let token11 = OnceToken(id: 11)
    group.addTask(name: "once-11", executorPreference: executor) {
      print("name: \(Task.name ?? "nil")")
      token11.finish()
    }
    await group.next()
    let token12 = OnceToken(id: 12)
    group.addTask(name: "once-12") {
      print("name: \(Task.name ?? "nil")")
      token12.finish()
    }
    await group.next()
    let token13 = OnceToken(id: 13)
    let added = group.addTaskUnlessCancelled(executorPreference: executor) {
      dispatchPrecondition(condition: .onQueue(executor.queue))
      token13.finish()
    }
    await group.next()
    print("added: \(added)")
  }
  await withDiscardingTaskGroup { group in
    let token14 = OnceToken(id: 14)
    group.addTask(name: "once-14", executorPreference: executor) {
      dispatchPrecondition(condition: .onQueue(executor.queue))
      print("name: \(Task.name ?? "nil")")
      token14.finish()
    }
  }
  // ONCE: once: name and executor preference
  // ONCE-NEXT: name: once-11
  // ONCE-NEXT: finish token 11
  // ONCE-NEXT: deinit token 11
  // ONCE-NEXT: name: once-12
  // ONCE-NEXT: finish token 12
  // ONCE-NEXT: deinit token 12
  // ONCE-NEXT: finish token 13
  // ONCE-NEXT: deinit token 13
  // ONCE-NEXT: added: true
  // ONCE-NEXT: name: once-14
  // ONCE-NEXT: finish token 14
  // ONCE-NEXT: deinit token 14
}
#endif // ONCE
