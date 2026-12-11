// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// The distributed thunk synthesized for the invalid synchronous
// 'nonisolatedSyncDistributed()' produces an 'await' warning at an unknown location.
// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unknown -verify-additional-prefix disabled- -target %target-swift-5.7-abi-triple -I %t 2>&1 %s
// RUN: %if swift_feature_NonisolatedDistributedFunctions %{ %target-swift-frontend -typecheck -verify -verify-ignore-unknown -verify-additional-prefix enabled- -enable-experimental-feature NonisolatedDistributedFunctions -target %target-swift-5.7-abi-triple -I %t 2>&1 %s %}
// REQUIRES: concurrency
// REQUIRES: distributed

import Distributed
import FakeDistributedActorSystems

@available(SwiftStdlib 5.5, *)
typealias DefaultDistributedActorSystem = FakeActorSystem

@propertyWrapper struct P {
  var wrappedValue = 0
}

distributed actor DA {

  let local: Int = 42
  // expected-note@-1{{access to property 'local' is only permitted within distributed actor 'DA'}}
  // expected-note@-2{{access to property 'local' is only permitted within distributed actor 'DA'}}
  // expected-note@-3{{access to property 'local' is only permitted within distributed actor 'DA'}}
  // expected-note@-4{{access to property 'local' is only permitted within distributed actor 'DA'}}

  var mutableState: Int = 0
  // expected-note@-1{{access to property 'mutableState' is only permitted within distributed actor 'DA'}}

  nonisolated let nope: Int = 13
  // expected-error@-1{{'nonisolated' can not be applied to distributed actor stored properties}}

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
  // actor, so it can't touch the actor's isolated state.
  nonisolated(nonsending) distributed func nonsendingDistributed() async {
    // expected-disabled-error@-1{{cannot declare method 'nonsendingDistributed()' as both 'nonisolated' and 'distributed'}}{{3-27=}}
    _ = self.local // expected-error{{distributed actor-isolated property 'local' can not be accessed from a nonisolated context}}
    self.mutableState = 1 // expected-error{{distributed actor-isolated property 'mutableState' can not be accessed from a nonisolated context}}
    _ = self.id // ok, always available
  }

  nonisolated distributed func plainNonisolatedDistributed() async -> Int {
    // expected-disabled-error@-1{{cannot declare method 'plainNonisolatedDistributed()' as both 'nonisolated' and 'distributed'}}{{3-15=}}
    return self.local // expected-error{{distributed actor-isolated property 'local' can not be accessed from a nonisolated context}}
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
