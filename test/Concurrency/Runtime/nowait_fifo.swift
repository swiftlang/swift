// RUN: %target-run-simple-swift(-parse-as-library -target %target-swift-6.2-abi-triple -enable-experimental-feature OnewayCalls) | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: executable_test
// REQUIRES: concurrency_runtime
// REQUIRES: swift_feature_OnewayCalls

// UNSUPPORTED: back_deployment_runtime

// 'nowait' delivers to an actor in FIFO order: successive 'nowait a.tell(i)'
// calls are enqueued on the actor's serial executor in program order, so they
// run in exactly that order. A final awaited call drains the mailbox and, by
// FIFO, observes every prior message.
//
// This holds for synchronous and 'async' callees alike, and for every kind of
// actor isolated callee: a method of an actor (also an existential one, or
// one with a custom executor), a function isolated to a global actor, a
// function with an 'isolated' parameter, and an isolated function value

actor Mailbox {
  var received: [Int] = []

  func tell(_ n: Int) {
    received.append(n)
    print("got \(n)")
  }

  func tellAsync(_ n: Int) async {
    received.append(n)
  }

  func drain() -> [Int] { received }

  // A 'nowait' to the actor's own method is not run right away, but enqueued
  // behind the running method
  func nowaitToSelf() {
    nowait self.tellAsync(2)
    nowait tell(3)
    received.append(1)
  }
}

protocol Tellable: Actor {
  func tell(_ n: Int)
  func tellAsync(_ n: Int) async
  func drain() -> [Int]
}

extension Mailbox: Tellable {}

// An actor with a custom executor: it runs on the executor of another actor
actor CustomExecutorMailbox: Tellable {
  let host = Mailbox()
  nonisolated var unownedExecutor: UnownedSerialExecutor {
    host.unownedExecutor
  }

  var received: [Int] = []
  func tell(_ n: Int) { received.append(n) }
  func tellAsync(_ n: Int) async { received.append(n) }
  func drain() -> [Int] { received }
}

@globalActor actor CustomGlobalActor {
  static let shared = CustomGlobalActor()
}

@CustomGlobalActor var customGlobalActorReceived: [Int] = []
@CustomGlobalActor func customGlobalActorTell(_ n: Int) {
  customGlobalActorReceived.append(n)
}
@CustomGlobalActor func customGlobalActorTellAsync(_ n: Int) async {
  customGlobalActorReceived.append(n)
}
@CustomGlobalActor func customGlobalActorDrain() -> [Int] {
  customGlobalActorReceived
}

@MainActor var mainActorReceived: [Int] = []
@MainActor func mainActorTell(_ n: Int) { mainActorReceived.append(n) }
@MainActor func mainActorTellAsync(_ n: Int) async { mainActorReceived.append(n) }

func isolatedTell(_ m: isolated Mailbox, _ n: Int) { m.received.append(n) }
func isolatedTellAsync(_ m: isolated Mailbox, _ n: Int) async {
  m.received.append(n)
}

// Polls until 'done' returns true, and fails instead of hanging forever if the
// fire-and-forget calls never run
func waitUntil(_ done: () async -> Bool) async {
  for _ in 0 ..< 1_000_000 {
    if await done() {
      return
    }
    await Task.yield()
  }
  fatalError("timed out waiting for the 'nowait' calls to run")
}

func nowaitToExistential(_ t: any Tellable) {
  for i in 1 ... 8 {
    if i.isMultiple(of: 2) {
      nowait t.tellAsync(i)
    } else {
      nowait t.tell(i)
    }
  }
}

func nowaitToGeneric(_ t: some Tellable) {
  for i in 1 ... 8 {
    if i.isMultiple(of: 2) {
      nowait t.tellAsync(i)
    } else {
      nowait t.tell(i)
    }
  }
}

@main struct Main {
  static func main() async {
    let m = Mailbox()
    for i in 1 ... 8 {
      nowait m.tell(i)
    }
    let all = await m.drain()
    print("order: \(all)")
    // CHECK: got 1
    // CHECK-NEXT: got 2
    // CHECK-NEXT: got 3
    // CHECK-NEXT: got 4
    // CHECK-NEXT: got 5
    // CHECK-NEXT: got 6
    // CHECK-NEXT: got 7
    // CHECK-NEXT: got 8
    // CHECK-NEXT: order: [1, 2, 3, 4, 5, 6, 7, 8]

    // 'async' methods, also mixed with synchronous ones
    let asyncMailbox = Mailbox()
    for i in 1 ... 8 {
      nowait asyncMailbox.tellAsync(i)
    }
    print("async: \(await asyncMailbox.drain())")
    // CHECK: async: [1, 2, 3, 4, 5, 6, 7, 8]

    let mixed = Mailbox()
    for i in 1 ... 8 {
      if i.isMultiple(of: 2) {
        nowait mixed.tellAsync(i)
      } else {
        nowait mixed.tell(i)
      }
    }
    print("mixed: \(await mixed.drain())")
    // CHECK: mixed: [1, 2, 3, 4, 5, 6, 7, 8]

    let toSelf = Mailbox()
    await toSelf.nowaitToSelf()
    await waitUntil { await toSelf.drain().count == 3 }
    print("to self: \(await toSelf.drain())")
    // CHECK: to self: [1, 2, 3]

    // Existential and generic receivers
    let existential = Mailbox()
    nowaitToExistential(existential)
    print("existential: \(await existential.drain())")
    // CHECK: existential: [1, 2, 3, 4, 5, 6, 7, 8]

    let generic = Mailbox()
    nowaitToGeneric(generic)
    print("generic: \(await generic.drain())")
    // CHECK: generic: [1, 2, 3, 4, 5, 6, 7, 8]

    // An actor with a custom executor
    let custom = CustomExecutorMailbox()
    for i in 1 ... 8 {
      if i.isMultiple(of: 2) {
        nowait custom.tellAsync(i)
      } else {
        nowait custom.tell(i)
      }
    }
    await waitUntil { await custom.drain().count == 8 }
    print("custom executor: \(await custom.drain())")
    // CHECK: custom executor: [1, 2, 3, 4, 5, 6, 7, 8]

    let customExistential = CustomExecutorMailbox()
    nowaitToExistential(customExistential)
    await waitUntil { await customExistential.drain().count == 8 }
    print("custom executor existential: \(await customExistential.drain())")
    // CHECK: custom executor existential: [1, 2, 3, 4, 5, 6, 7, 8]

    // Functions isolated to a global actor
    for i in 1 ... 8 {
      if i.isMultiple(of: 2) {
        nowait customGlobalActorTellAsync(i)
      } else {
        nowait customGlobalActorTell(i)
      }
    }
    await waitUntil { await customGlobalActorDrain().count == 8 }
    print("global actor: \(await customGlobalActorDrain())")
    // CHECK: global actor: [1, 2, 3, 4, 5, 6, 7, 8]

    for i in 1 ... 8 {
      if i.isMultiple(of: 2) {
        nowait mainActorTellAsync(i)
      } else {
        nowait mainActorTell(i)
      }
    }
    await waitUntil { mainActorReceived.count == 8 }
    print("main actor: \(mainActorReceived)")
    // CHECK: main actor: [1, 2, 3, 4, 5, 6, 7, 8]

    // Functions with an 'isolated' parameter
    let isolatedParameter = Mailbox()
    for i in 1 ... 8 {
      if i.isMultiple(of: 2) {
        nowait isolatedTellAsync(isolatedParameter, i)
      } else {
        nowait isolatedTell(isolatedParameter, i)
      }
    }
    await waitUntil { await isolatedParameter.drain().count == 8 }
    print("isolated parameter: \(await isolatedParameter.drain())")
    // CHECK: isolated parameter: [1, 2, 3, 4, 5, 6, 7, 8]

    // Isolated function values
    let globalActorValue: @CustomGlobalActor (Int) -> Void = { n in
      customGlobalActorReceived.append(n)
    }
    let globalActorValueAsync: @CustomGlobalActor (Int) async -> Void = { n in
      customGlobalActorReceived.append(n)
    }
    for i in 9 ... 16 {
      if i.isMultiple(of: 2) {
        nowait globalActorValueAsync(i)
      } else {
        nowait globalActorValue(i)
      }
    }
    await waitUntil { await customGlobalActorDrain().count == 16 }
    print("global actor value: \(await customGlobalActorDrain().dropFirst(8))")
    // CHECK: global actor value: [9, 10, 11, 12, 13, 14, 15, 16]

    let isolatedValueMailbox = Mailbox()
    let isolatedValue: (isolated Mailbox, Int) -> Void = { m, n in
      m.received.append(n)
    }
    let isolatedValueAsync: (isolated Mailbox, Int) async -> Void = { m, n in
      m.received.append(n)
    }
    for i in 1 ... 8 {
      if i.isMultiple(of: 2) {
        nowait isolatedValueAsync(isolatedValueMailbox, i)
      } else {
        nowait isolatedValue(isolatedValueMailbox, i)
      }
    }
    await waitUntil { await isolatedValueMailbox.drain().count == 8 }
    print("isolated parameter value: \(await isolatedValueMailbox.drain())")
    // CHECK: isolated parameter value: [1, 2, 3, 4, 5, 6, 7, 8]
  }
}
