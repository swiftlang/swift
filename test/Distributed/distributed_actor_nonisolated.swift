// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// The distributed thunk synthesized for the invalid synchronous
// 'nonisolatedSyncDistributed()' produces an 'await' warning at an unknown location.
// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unknown -verify-additional-prefix disabled- -target %target-swift-5.7-abi-triple -I %t 2>&1 %s
// RUN: %if swift_feature_NonisolatedDistributedFunctions %{ %target-swift-frontend -typecheck -verify -verify-ignore-unknown -verify-additional-prefix enabled- -enable-experimental-feature NonisolatedDistributedFunctions -target %target-swift-5.7-abi-triple -I %t 2>&1 %s %}
// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: synchronization

import Distributed
import FakeDistributedActorSystems
import Synchronization

@available(SwiftStdlib 5.5, *)
typealias DefaultDistributedActorSystem = FakeActorSystem

@propertyWrapper struct P {
  var wrappedValue = 0
}

distributed actor DA {

  let local: Int = 42
  // expected-note@-1{{access to property 'local' is only permitted within distributed actor 'DA'}}
  // expected-note@-2{{access to property 'local' is only permitted within distributed actor 'DA'}}
  // expected-disabled-note@-3{{access to property 'local' is only permitted within distributed actor 'DA'}}
  // expected-disabled-note@-4{{access to property 'local' is only permitted within distributed actor 'DA'}}

  var mutableState: Int = 0
  // expected-note@-1{{access to property 'mutableState' is only permitted within distributed actor 'DA'}}

  nonisolated let nope: Int = 13
  // expected-disabled-error@-1{{'nonisolated' can not be applied to distributed actor stored properties}}

  nonisolated var computedNonisolated: Int {
    // nonisolated computed properties are outside of the actor and as such cannot access local
    _ = self.local // expected-error{{distributed actor-isolated property 'local' can not be accessed from a nonisolated context}}

    _ = self.id // ok, special handled and always available
    _ = self.actorSystem // ok, special handled and always available
  }

  distributed func dist() {}

  nonisolated func access() async throws {
    _ = self.id // ok
    _ = self.actorSystem // ok
    
    // self is a distributed actor self is NOT isolated
    _ = self.local // expected-error{{distributed actor-isolated property 'local' can not be accessed from a nonisolated context}}
    _ = try await self.dist() // ok, was made implicitly throwing and async
    _ = self.computedNonisolated // it's okay, only the body of computedNonisolated is wrong
  }

  nonisolated distributed func nonisolatedDistributed() async {
    // expected-disabled-error@-1{{cannot declare method 'nonisolatedDistributed()' as both 'nonisolated' and 'distributed'}}{{3-15=}}
    fatalError()
  }

  distributed nonisolated func distributedNonisolated() async {
    // expected-disabled-error@-1{{cannot declare method 'distributedNonisolated()' as both 'nonisolated' and 'distributed'}}{{15-27=}}
    fatalError()
  }

  // With NonisolatedDistributedFunctions an 'async' distributed func may be
  // 'nonisolated' or 'nonisolated(nonsending)'. It is not isolated to the
  // actor, so it can't touch the actor's mutable state. Its 'self' is known to
  // be local though, so like for actors, an immutable 'Sendable' value is ok.
  nonisolated(nonsending) distributed func nonsendingDistributed() async {
    // expected-disabled-error@-1{{cannot declare method 'nonsendingDistributed()' as both 'nonisolated' and 'distributed'}}{{3-27=}}
    _ = self.local // expected-disabled-error{{distributed actor-isolated property 'local' can not be accessed from a nonisolated context}}
    self.mutableState = 1 // expected-disabled-error{{distributed actor-isolated property 'mutableState' can not be accessed from a nonisolated context}}
    // expected-enabled-error@-1{{actor-isolated property 'mutableState' can not be mutated from a nonisolated context}}
    // expected-enabled-note@-2{{consider declaring an isolated method on 'DA' to perform the mutation}}
    _ = self.id // ok, always available
  }

  nonisolated distributed func plainNonisolatedDistributed() async -> Int {
    // expected-disabled-error@-1{{cannot declare method 'plainNonisolatedDistributed()' as both 'nonisolated' and 'distributed'}}{{3-15=}}
    return self.local // expected-disabled-error{{distributed actor-isolated property 'local' can not be accessed from a nonisolated context}}
  }

  nonisolated distributed func nonisolatedSyncDistributed() {}
  // expected-disabled-error@-1{{cannot declare method 'nonisolatedSyncDistributed()' as both 'nonisolated' and 'distributed'}}{{3-15=}}
  // expected-enabled-error@-2{{'nonisolated' distributed instance method 'nonisolatedSyncDistributed()' must be 'async'}}{{3-15=}}

  nonisolated lazy var a = 0 // expected-error {{'nonisolated' can not be applied to distributed actor stored properties}}
  @P nonisolated var b = 0 // expected-error {{'nonisolated' can not be applied to distributed actor stored properties}}

  // Static storage is not per instance, so it exists on remote references too
  nonisolated static let staticConstant: Int = 1
  nonisolated(unsafe) static var staticVariable: Int = 1
  nonisolated static var staticMutable: Int = 1
  // expected-error@-1{{'nonisolated' cannot be applied to mutable stored properties}}
  // expected-note@-2{{convert 'staticMutable' to a 'let' constant or consider declaring it 'nonisolated(unsafe)' if manually managing concurrency safety}}

}

func test_nonisolated_static_storage() {
  _ = DA.staticConstant
  _ = DA.staticVariable
}

nonisolated extension DA { // expected-note{{isolation inherited from this extension}}
  distributed func inferredNonisolatedFunc() async {}
  // expected-error@-1{{distributed instance method 'inferredNonisolatedFunc()' cannot be 'nonisolated'}}
}

func invalidIsolatedCall<DA: DistributedActor> (
  to actor: DA,
  queue: AsyncStream<@Sendable (isolated DA) async -> Void>
) {
  Task {
    // expected-note@+1 {{let declared here}}
    for await closure in queue {
      // expected-warning@+1 {{distributed actor-isolated let 'closure' can not be accessed from a nonisolated context; this is an error in the Swift 6 language mode}}
      await closure(actor)
    }
  }
}

func test_nonisolated_distributed_calls(da: DA) async throws {
  // Called through the distributed thunk either way.
  try await da.nonsendingDistributed()
  try await da.nonisolatedDistributed()
}

protocol NonisolatedRequirements: DistributedActor {
  nonisolated(nonsending) distributed func nonsendingRequirement() async
  // expected-disabled-error@-1{{cannot declare method 'nonsendingRequirement()' as both 'nonisolated' and 'distributed'}}{{3-27=}}

  nonisolated distributed func syncRequirement()
  // expected-disabled-error@-1{{cannot declare method 'syncRequirement()' as both 'nonisolated' and 'distributed'}}{{3-15=}}
  // expected-enabled-error@-2{{'nonisolated' distributed instance method 'syncRequirement()' must be 'async'}}{{3-15=}}

  @concurrent distributed func concurrentRequirement() async
}

func test_nonisolated_distributed_requirement_calls<T: NonisolatedRequirements>(_ t: T) async throws {
  // The actor may be remote, so these calls go through the distributed thunk
  // and can throw.
  await t.nonsendingRequirement()
  // expected-error@-1{{call can throw but is not marked with 'try'}}
  // expected-note@-2{{did you mean to use 'try'?}}
  // expected-note@-3{{did you mean to handle error as optional value?}}
  // expected-note@-4{{did you mean to disable error propagation?}}
  await t.concurrentRequirement()
  // expected-error@-1{{call can throw but is not marked with 'try'}}
  // expected-note@-2{{did you mean to use 'try'?}}
  // expected-note@-3{{did you mean to handle error as optional value?}}
  // expected-note@-4{{did you mean to disable error propagation?}}
  try await t.nonsendingRequirement()
  try await t.concurrentRequirement()
}

// ==== -----------------------------------------------------------------------
// MARK: Known-local 'self' in nonisolated distributed functions

// Without NonisolatedDistributedFunctions the 'self' of a '@concurrent'
// distributed func is not known to be local, calls on it go through the thunk
distributed actor ConcurrentSelf {
  distributed func target() {}

  @concurrent distributed func conc() async throws {
    try await self.target()
    // expected-enabled-warning@-1{{no calls to throwing functions occur within 'try' expression}}
  }
}

#if hasFeature(NonisolatedDistributedFunctions)
class NonSendable {}

distributed actor KnownLocalSelf {
  let isolatedLet: Int = 1
  let nonSendableLet = NonSendable()
  var state: Int = 0

  distributed func target() {}
  func isolatedHelper() {}

  nonisolated(nonsending) distributed func nonsending() async {
    // Direct calls, neither 'try' nor the distributed thunk are needed
    await self.target()
    await target()
    await self.isolatedHelper()
    _ = await self.state

    // Not isolated to the actor, but like for actors an immutable 'Sendable'
    // value is safe to read
    _ = self.isolatedLet
    _ = self.nonSendableLet // expected-enabled-error{{actor-isolated property 'nonSendableLet' cannot be accessed from outside of the actor}}

    Task {
      await self.target()
    }
    let closure = { [self] () async in
      await self.target()
    }
    await closure()
  }

  nonisolated distributed func plainNonisolated() async {
    await self.target()
    _ = self.isolatedLet
    _ = self.nonSendableLet // expected-enabled-error{{actor-isolated property 'nonSendableLet' cannot be accessed from outside of the actor}}
  }

  @concurrent distributed func concurrent() async {
    await self.target()
    _ = self.isolatedLet
    _ = self.nonSendableLet // expected-enabled-error{{actor-isolated property 'nonSendableLet' cannot be accessed from outside of the actor}}
  }

  // Not distributed, so may run on a remote proxy, 'self' is not known-local
  nonisolated func notDistributed() async throws {
    try await self.target()
  }
}

extension KnownLocalSelf {
  nonisolated(nonsending) distributed func inExtension() async {
    await self.target()
    _ = self.isolatedLet
  }
}
#endif

// ==== -----------------------------------------------------------------------
// MARK: Local-only nonisolated stored properties

#if hasFeature(NonisolatedDistributedFunctions)
protocol HasName {
  var name: String { get }
}

@available(SwiftStdlib 6.0, *)
distributed actor LocalOnly {
  nonisolated let name: String
  // expected-enabled-error@-1{{nonisolated stored property 'name' of distributed actor 'LocalOnly' cannot satisfy requirement 'name' of protocol 'HasName'}}
  nonisolated let log = Mutex<[String]>([])
  nonisolated let hits = Atomic<Int>(0)
  nonisolated(unsafe) var unsafeCounter: Int = 0
  nonisolated(unsafe) let unsafeName: String = ""
  // expected-enabled-warning@-1{{'(unsafe)' is unnecessary for a constant distributed actor property with 'Sendable' type 'String', consider removing it}}{{14-22=}}

  nonisolated let nonSendable = NonSendable()
  // expected-enabled-error@-1{{'nonisolated' can not be applied to variable with non-'Sendable' type 'NonSendable'}}
  nonisolated var mutable: Int = 0
  // expected-enabled-error@-1{{'nonisolated' cannot be applied to mutable stored properties}}{{14-14=(unsafe)}}
  // expected-enabled-note@-2{{convert 'mutable' to a 'let' constant or consider declaring it 'nonisolated(unsafe)' if manually managing concurrency safety}}
  nonisolated lazy var lazyName = "" // expected-enabled-error{{'nonisolated' can not be applied to distributed actor stored properties}}
  @P nonisolated var wrapped = 0 // expected-enabled-error{{'nonisolated' can not be applied to distributed actor stored properties}}

  init(name: String, actorSystem: FakeActorSystem) {
    self.actorSystem = actorSystem
    self.name = name
    _ = self.name
    Task { _ = self.name }
  }

  init(asyncName: String, actorSystem: FakeActorSystem) async {
    self.actorSystem = actorSystem
    self.name = asyncName
    _ = self.name
  }

  deinit {
    _ = self.name
    _ = hits.load(ordering: .relaxed)
  }

  func isolatedFunc(other: LocalOnly) {
    _ = name
    _ = self.name
    unsafeCounter += 1
    Task.detached { _ = self.name }
    _ = other.name // expected-enabled-error{{nonisolated stored property 'name' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
    // expected-enabled-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}
  }

  distributed func count() -> Int { log.withLock { $0.count } }
  distributed var computed: String { name }

  nonisolated(nonsending) distributed func nonsending() async -> String {
    hits.add(1, ordering: .relaxed)
    unsafeCounter += 1
    Task { _ = self.name }
    let n = await count()
    return log.withLock { Array($0.prefix(n)) }.joined() + name
  }

  nonisolated distributed func plain() async {
    log.withLock { $0.append(name) }
  }

  @concurrent distributed func concurrent() async {
    _ = name
  }

  // Not distributed, so may run on a remote proxy
  nonisolated var description: String {
    name // expected-enabled-error{{nonisolated stored property 'name' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
    // expected-enabled-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}
  }

  nonisolated func helper() -> String {
    name // expected-enabled-error{{nonisolated stored property 'name' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
    // expected-enabled-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}
  }

  func keyPathWithinActor() {
    _ = \Self.name // expected-enabled-error{{cannot form key path to nonisolated stored property 'name' of distributed actor 'LocalOnly', because it may be remote}}
  }
}

@available(SwiftStdlib 6.0, *)
extension LocalOnly {
  nonisolated distributed func inExtension() async -> String { name }

  // A delegating initializer may delegate to one that resolves 'self' to a
  // remote actor, e.g. 'init(from:)', so its 'self' is not known to be local
  init(delegating name: String, actorSystem: FakeActorSystem) {
    self.init(name: name, actorSystem: actorSystem)
    _ = self.name // expected-enabled-error{{nonisolated stored property 'name' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
    // expected-enabled-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}
  }
}

@available(SwiftStdlib 6.0, *)
extension LocalOnly: HasName {}

@dynamicMemberLookup
struct Box<T> {
  var value: T
  subscript<U>(dynamicMember keyPath: KeyPath<T, U>) -> U { value[keyPath: keyPath] }
}

func modify(_ value: inout Int) {}

@available(SwiftStdlib 6.0, *)
func test_local_only_access(system: FakeActorSystem, id: LocalOnly.ID, box: Box<LocalOnly>) async throws {
  let fresh = LocalOnly(name: "x", actorSystem: system)
  _ = fresh.name // expected-enabled-error{{nonisolated stored property 'name' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
  // expected-enabled-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}

  let remote = try LocalOnly.resolve(id: id, using: system)
  _ = remote.name // expected-enabled-error{{nonisolated stored property 'name' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
  // expected-enabled-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}
  _ = await remote.name // expected-enabled-error{{nonisolated stored property 'name' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
  // expected-enabled-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}
  // expected-enabled-warning@-2{{no 'async' operations occur within 'await' expression}}
  remote.unsafeCounter = 1 // expected-enabled-error{{nonisolated stored property 'unsafeCounter' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
  // expected-enabled-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}
  modify(&remote.unsafeCounter) // expected-enabled-error{{nonisolated stored property 'unsafeCounter' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
  // expected-enabled-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}
  let closure = { remote.name } // expected-enabled-error{{nonisolated stored property 'name' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
  // expected-enabled-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}
  _ = closure

  _ = try await remote.nonsending()
  _ = await remote.whenLocal { $0.name }

  _ = \LocalOnly.name // expected-enabled-error{{cannot form key path to nonisolated stored property 'name' of distributed actor 'LocalOnly', because it may be remote}}
  let keyPath: KeyPath<LocalOnly, String> = \.name // expected-enabled-error{{cannot form key path to nonisolated stored property 'name' of distributed actor 'LocalOnly', because it may be remote}}
  _ = keyPath
  _ = box.name // expected-enabled-error{{cannot form key path to nonisolated stored property 'name' of distributed actor 'LocalOnly', because it may be remote}}

  // Unapplied references would bypass the distributed thunk, so the body
  // could run on a remote actor
  let unapplied: (LocalOnly) -> () async throws -> String = LocalOnly.nonsending // expected-enabled-error{{call can throw, but it is not marked with 'try' and it is executed in a non-throwing autoclosure}}
  let partial: (LocalOnly) -> () async throws -> String = { $0.nonsending } // expected-enabled-error{{can not be partially applied on a potentially remote distributed actor}}
  _ = (unapplied, partial)
}
#endif
