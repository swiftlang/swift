// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-6.0-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeNonsendingActorSystems.swiftmodule -module-name FakeNonsendingActorSystems -target %target-swift-6.0-abi-triple -I %t %S/../Inputs/FakeNonsendingActorSystems.swift

// Deploying to an older runtime emits the legacy accessor, which can't pass
// on the caller's isolation. Only Apple platforms have older runtimes.
// RUN: %if VENDOR=apple %{ %target-build-swift -module-name main -target %target-swift-6.0-abi-triple -enable-experimental-feature NonisolatedDistributedFunctions -j2 -parse-as-library -plugin-path %swift-plugin-dir -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift %S/../Inputs/FakeNonsendingActorSystems.swift -o %t/a.out %}
// RUN: %if VENDOR=apple %{ %target-codesign %t/a.out %}
// RUN: %if VENDOR=apple %{ %target-run %t/a.out | %FileCheck %s --check-prefixes=CHECK,LEGACY --enable-var-scope %}

// Deploying to a runtime with swift_distributed_execute_target_with_isolation
// passes the caller's isolation through executeDistributedTarget.
// RUN: %target-build-swift -module-name main -target %target-future-triple -enable-experimental-feature NonisolatedDistributedFunctions -D CALLER_ISOLATED_ACCESSOR -j2 -parse-as-library -plugin-path %swift-plugin-dir -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift %S/../Inputs/FakeNonsendingActorSystems.swift -o %t/a-isolated.out
// RUN: %target-codesign %t/a-isolated.out
// RUN: %target-run %t/a-isolated.out | %FileCheck %s --check-prefixes=CHECK,ISOLATED --enable-var-scope
// RUN: %if tsan_runtime %{ %target-build-swift -module-name main -target %target-future-triple -enable-experimental-feature NonisolatedDistributedFunctions -D CALLER_ISOLATED_ACCESSOR -j2 -parse-as-library -sanitize=thread -plugin-path %swift-plugin-dir -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift %S/../Inputs/FakeNonsendingActorSystems.swift -o %t/a.tsan.out %}
// RUN: %if tsan_runtime %{ %target-codesign %t/a.tsan.out %}
// RUN: %if tsan_runtime %{ %target-run %t/a.tsan.out | %FileCheck %s --check-prefixes=CHECK,ISOLATED --enable-var-scope %}

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_NonisolatedDistributedFunctions

// rdar://76038845
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// FIXME(distributed): Distributed actors currently have some issues on windows, isRemote always returns false. rdar://82593574
// UNSUPPORTED: OS=windows-msvc

import Dispatch
import Distributed
import FakeDistributedActorSystems
import FakeNonsendingActorSystems
import Synchronization

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

distributed actor Service {
  nonisolated(nonsending) distributed func echo(name: String) async -> String {
    "Echo: \(name) (impl on: \(self.id))"
  }

  // Must run on the caller's executor, not hop to the actor or the generic executor.
  nonisolated(nonsending) distributed func assertOnMainActor() async {
    MainActor.preconditionIsolated()
  }

  @concurrent distributed func concurrentEcho(name: String) async -> String {
    "Concurrent echo: \(name) (impl on: \(self.id))"
  }
}

// This system's `remoteCall` calls `executeDistributedTarget` on the isolation
// of its own caller, so a `nonisolated(nonsending)` target should run there too.
distributed actor ServiceOnNonsendingSystem {
  typealias ActorSystem = FakeNonsendingRoundtripActorSystem

  nonisolated(nonsending) distributed func whereAmI() async -> String {
    whereIsThis(#isolation)
  }

  nonisolated(nonsending) distributed func genericWhereAmI<T: Codable & Sendable>(_ value: T) async -> String {
    "\(value) \(whereIsThis(#isolation))"
  }

  nonisolated(nonsending) distributed func typedThrowWhereAmI() async throws(ServiceError) {
    throw ServiceError(message: whereIsThis(#isolation))
  }

  nonisolated(nonsending) distributed func echoNumber(_ number: Int) async -> Int {
    number
  }
}

distributed actor GenericServiceOnNonsendingSystem<Element: Codable & Sendable> {
  typealias ActorSystem = FakeNonsendingRoundtripActorSystem

  nonisolated(nonsending) distributed func whereAmI(_ element: Element) async -> String {
    "\(element) \(whereIsThis(#isolation))"
  }
}

struct ServiceError: Error, Codable {
  let message: String
}

// Checks that a `nonisolated(nonsending)` target delivered through
// `executeDistributedTarget` runs where it should. `isolation` is the
// target's `#isolation`, the isolation value it was called with, which alone
// doesn't prove it is running on that executor, so check both.
//
// Pass `#isolation` as an argument rather than reading it in `precondition`'s
// autoclosure: inside it, `#isolation` does not evaluate to the function's
// isolation.
func whereIsThis(_ isolation: (any Actor)?) -> String {
#if CALLER_ISOLATED_ACCESSOR
  precondition(isolation === MainActor.shared,
               "executeDistributedTarget did not pass on the caller's isolation")
  MainActor.preconditionIsolated("not running on the caller's executor")
  return "on the caller's isolation"
#else
  // The legacy accessor enters the target on the generic executor.
  precondition(isolation == nil, "expected no isolation")
  dispatchPrecondition(condition: .notOnQueue(.main))
  return "on the generic executor"
#endif
}

// ==== ------------------------------------------------------------------------
// MARK: Protocol requirements

@Resolvable
protocol StatelessService: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  nonisolated(nonsending) distributed func echo(name: String) async -> String
  @concurrent distributed func concurrentEcho(name: String) async -> String
}

extension Service: StatelessService {}

protocol MixedIsolation: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  distributed func isolatedRequirement() async -> String
  nonisolated(nonsending) distributed func nonsendingRequirement() async -> String
}

distributed actor MixedService: MixedIsolation {
  // A `nonisolated(nonsending)` witness for an isolated requirement.
  nonisolated(nonsending) distributed func isolatedRequirement() async -> String {
    "nonsending witness"
  }

  // An isolated witness for a `nonisolated(nonsending)` requirement still
  // runs on the actor.
  distributed func nonsendingRequirement() async -> String {
    self.preconditionIsolated("isolated witness is not running on its actor")
    return "isolated witness"
  }
}

@Resolvable
protocol WhereAmI: DistributedActor where ActorSystem == FakeNonsendingRoundtripActorSystem {
  nonisolated(nonsending) distributed func whereAmI() async -> String
}

extension ServiceOnNonsendingSystem: WhereAmI {}

// ==== Test -------------------------------------------------------------------

@MainActor
func test() async throws {
  let system = DefaultDistributedActorSystem()

  let local = Service(actorSystem: system)
  let ref = try Service.resolve(id: local.id, using: system)

  // A local call goes through the thunk's local branch, which runs the
  // 'nonisolated(nonsending)' function on the caller's isolation.
  try await local.assertOnMainActor()
  print("local call stayed on the main actor")
  // CHECK: local call stayed on the main actor

  let reply = try await ref.echo(name: "Caplin")
  // CHECK: > encode argument name:name, value: Caplin
  // CHECK: >> remoteCall
  // CHECK: > decode argument: Caplin
  // CHECK: << onReturn: Echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))
  print("got: \(reply)")
  // CHECK: got: Echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))

  let concurrentReply = try await ref.concurrentEcho(name: "Caplin")
  // CHECK: >> remoteCall
  // CHECK: << onReturn: Concurrent echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))
  print("got: \(concurrentReply)")
  // CHECK: got: Concurrent echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))

  // A remote call, delivered through executeDistributedTarget.
  let nonsendingSystem = FakeNonsendingRoundtripActorSystem()
  let nsLocal = ServiceOnNonsendingSystem(actorSystem: nonsendingSystem)
  let nsRef = try ServiceOnNonsendingSystem.resolve(id: nsLocal.id, using: nonsendingSystem)
  print("received: \(try await nsRef.whereAmI())")
  // LEGACY: received: on the generic executor
  // ISOLATED: received: on the caller's isolation

  // Generic targets and typed throws, through the same accessor.
  print("received: \(try await nsRef.genericWhereAmI(42))")
  // LEGACY: received: 42 on the generic executor
  // ISOLATED: received: 42 on the caller's isolation
  do {
    try await nsRef.typedThrowWhereAmI()
  } catch let error as ServiceError {
    print("caught: \(error.message)")
  }
  // CHECK: << remoteCall throw: ServiceError
  // LEGACY: caught: on the generic executor
  // ISOLATED: caught: on the caller's isolation

  // Concurrent calls each get their own reply.
  let numbers = try await withThrowingTaskGroup(of: (Int, Int).self) { group in
    for number in 0..<100 {
      group.addTask { (number, try await nsRef.echoNumber(number)) }
    }
    return try await group.reduce(into: [(Int, Int)]()) { $0.append($1) }
  }
  print("concurrent replies match: \(numbers.count == 100 && numbers.allSatisfy { $0.0 == $0.1 })")
  // CHECK: concurrent replies match: true

  // The fake system assigns every actor the same ID, so use another one.
  let genericSystem = FakeNonsendingRoundtripActorSystem()
  let genericLocal = GenericServiceOnNonsendingSystem<String>(actorSystem: genericSystem)
  let genericRef = try GenericServiceOnNonsendingSystem<String>.resolve(id: genericLocal.id, using: genericSystem)
  print("received: \(try await genericRef.whereAmI("element"))")
  // LEGACY: received: element on the generic executor
  // ISOLATED: received: element on the caller's isolation

  // Calls through protocol requirements go through the distributed thunk too.
  let anyService: any StatelessService = ref
  print("through any: \(try await anyService.echo(name: "Any"))")
  // CHECK: >> remoteCall
  // CHECK: through any: Echo: Any (impl on: ActorAddress(address: "<unique-id>"))

  let stub = try $StatelessService.resolve(id: local.id, using: system)
  print("through stub: \(try await stub.echo(name: "Stub"))")
  // CHECK: >> remoteCall
  // CHECK: > execute distributed target: main.$StatelessService.echo(name:), identifier: $s4main17$StatelessServiceC4echo4nameS2S_tYaKFTE
  // CHECK: through stub: Echo: Stub (impl on: ActorAddress(address: "<unique-id>"))
  print("through stub: \(try await stub.concurrentEcho(name: "Stub"))")
  // CHECK: >> remoteCall
  // CHECK: > execute distributed target: main.$StatelessService.concurrentEcho(name:), identifier: $s4main17$StatelessServiceC14concurrentEcho4nameS2S_tYaKFTE
  // CHECK: through stub: Concurrent echo: Stub (impl on: ActorAddress(address: "<unique-id>"))

  let mixedLocal = MixedService(actorSystem: system)
  let mixedRemote: any MixedIsolation = try MixedService.resolve(id: mixedLocal.id, using: system)
  for mixed in [mixedLocal as any MixedIsolation, mixedRemote] {
    print("mixed: \(try await mixed.isolatedRequirement())")
    print("mixed: \(try await mixed.nonsendingRequirement())")
  }
  // CHECK: mixed: nonsending witness
  // CHECK: mixed: isolated witness
  // CHECK: >> remoteCall
  // CHECK: mixed: nonsending witness
  // CHECK: >> remoteCall
  // CHECK: mixed: isolated witness

  // A remote call through the stub is delivered with the protocol
  // requirement's accessor, which also passes on the caller's isolation.
  let whereStub = try $WhereAmI.resolve(id: nsLocal.id, using: nonsendingSystem)
  print("received through stub: \(try await whereStub.whereAmI())")
  // CHECK: > execute distributed target: main.$WhereAmI.whereAmI()
  // LEGACY: received through stub: on the generic executor
  // ISOLATED: received through stub: on the caller's isolation
}

// ==== -----------------------------------------------------------------------
// MARK: Local-only nonisolated state

@available(SwiftStdlib 6.0, *)
distributed actor Counter {
  nonisolated let name: String
  nonisolated let hits = Atomic<Int>(0)
  nonisolated let log = Mutex<[Int]>([])

  init(name: String, actorSystem: ActorSystem) {
    self.name = name
    self.actorSystem = actorSystem
  }

  // Must read the local state on the caller's executor
  nonisolated(nonsending) distributed func greetOnMainActor() async -> String {
    MainActor.preconditionIsolated()
    let hits = hits.add(1, ordering: .relaxed).newValue
    return "hello from \(name), hits: \(hits)"
  }

  nonisolated(nonsending) distributed func recordNonsending(_ value: Int) async {
    hits.add(1, ordering: .relaxed)
    log.withLock { $0.append(value) }
  }

  @concurrent distributed func recordConcurrent(_ value: Int) async {
    hits.add(1, ordering: .relaxed)
    log.withLock { $0.append(value) }
  }

  // Isolation does not protect the nonisolated state, so this takes the lock
  distributed func loggedCount() -> Int {
    log.withLock { $0.count }
  }

  nonisolated(nonsending) distributed func describeState() async -> String {
    let (count, sum) = log.withLock { ($0.count, $0.reduce(0, +)) }
    return "\(name): hits=\(hits.load(ordering: .relaxed)), logged=\(count), sum=\(sum)"
  }
}

@available(SwiftStdlib 6.0, *)
@MainActor
func test_nonsending_reads_local_state_on_main_actor(
    system: DefaultDistributedActorSystem
) async throws {
  let counter = Counter(name: "main", actorSystem: system)
  let greeting = try await counter.greetOnMainActor()
  print("greeting: \(greeting)")
  // CHECK: greeting: hello from main, hits: 1
}

@available(SwiftStdlib 6.0, *)
func test_concurrent_updates(system: DefaultDistributedActorSystem) async throws {
  let counter = Counter(name: "concurrent", actorSystem: system)
  let calls = 1000

  try await withThrowingTaskGroup(of: Void.self) { group in
    for i in 0..<calls {
      group.addTask {
        if i.isMultiple(of: 2) {
          try await counter.recordNonsending(i)
        } else {
          try await counter.recordConcurrent(i)
        }
      }
      // An isolated method reads the state concurrently
      if i.isMultiple(of: 100) {
        group.addTask { _ = try await counter.loggedCount() }
      }
    }
    try await group.waitForAll()
  }

  let state = try await counter.describeState()
  print("concurrent updates: \(state)")
  // CHECK: concurrent updates: concurrent: hits=1000, logged=1000, sum=499500
}

@available(SwiftStdlib 6.0, *)
func test_remote_roundtrip(system: DefaultDistributedActorSystem) async throws {
  let local = Counter(name: "roundtrip", actorSystem: system)
  let ref = try Counter.resolve(id: local.id, using: system)

  // The body runs on the receiving local instance, never on the proxy
  try await ref.recordNonsending(42)
  // CHECK: >> remoteCall
  let state = try await ref.describeState()
  // CHECK: >> remoteCall
  print("roundtrip: \(state)")
  // CHECK: roundtrip: roundtrip: hits=1, logged=1, sum=42
}

@main struct Main {
  static func main() async {
    try! await test()

    if #available(SwiftStdlib 6.0, *) {
      let system = DefaultDistributedActorSystem()
      try! await test_nonsending_reads_local_state_on_main_actor(system: system)
      try! await test_concurrent_updates(system: system)
      try! await test_remote_roundtrip(system: system)
    }
  }
}
