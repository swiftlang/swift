// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -plugin-path %swift-plugin-dir -I %t %s

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_OnewayCalls

// 'nowait' of a distributed method requires '@oneway' (R7).
// Calling a '@oneway' distributed method with 'nowait' is not supported yet
// (lifted in commit 6).

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

// ==== -----------------------------------------------------------------------
// MARK: Concrete distributed actor

@available(SwiftStdlib 6.6, *)
distributed actor Worker {
  distributed func pause() {}
  // expected-note@-1 4{{add '@oneway' to 'pause()'}}{{3-3=@oneway }}

  @oneway distributed func heartbeat() {}

  // On known-to-be-local isolated 'self', normal actor 'nowait' rules apply:
  // no '@oneway' and no 'try' required.
  func selfNowait() {
    nowait self.pause()
    nowait pause()
  }
}

@available(SwiftStdlib 6.6, *)
func testIsolatedParam(_ w: isolated Worker) {
  nowait w.pause()
  nowait w.heartbeat()
}

@available(SwiftStdlib 6.6, *)
func testWhenLocal(_ w: Worker) async {
  _ = await w.whenLocal { local in
    nowait local.pause()
  }
}

@available(SwiftStdlib 6.6, *)
func testConcrete(_ w: Worker) async throws {
  nowait w.pause()
  // expected-error@-1:3{{'nowait' of distributed instance method 'pause()' requires it to be '@oneway'}}
  // expected-note@-2:3{{use 'try await' to call distributed instance method 'pause()' and wait for its reply}}{{3-9=try await}}

  // When an explicit 'try' already covers 'nowait', the fix-it replaces
  // 'nowait' with 'await' instead of 'try await' (OQ-10).
  try nowait w.pause()
  // expected-warning@-1:3{{no calls to throwing functions occur within 'try' expression}}
  // expected-error@-2:7{{'nowait' of distributed instance method 'pause()' requires it to be '@oneway'}}
  // expected-note@-3:7{{use 'await' to call distributed instance method 'pause()' and wait for its reply}}{{7-13=await}}

  // '@oneway' distributed calls are not supported yet (until commit 6).
  nowait w.heartbeat()
  // expected-error@-1:3{{'nowait' of distributed instance method 'heartbeat()' is not supported yet}}

  // OK: waits for the reply
  try await w.pause()
  try await w.heartbeat()
}

// No 'try await' note in a synchronous context
@available(SwiftStdlib 6.6, *)
func testConcreteSync(_ w: Worker) throws {
  nowait w.pause()
  // expected-error@-1:3{{'nowait' of distributed instance method 'pause()' requires it to be '@oneway'}}
}

// 'await' cannot be combined with 'nowait'
@available(SwiftStdlib 6.6, *)
func testAwaitNowait(_ w: Worker) async throws {
  // expected-error@+1:3{{'await' cannot be combined with 'nowait'}}{{3-9=}}
  await nowait w.heartbeat()
  // expected-error@-1:9{{'nowait' of distributed instance method 'heartbeat()' is not supported yet}}
}

@available(SwiftStdlib 6.6, *)
func testOptionalChain(_ w: Worker?) async throws {
  nowait w?.pause()
  // expected-error@-1:3{{'nowait' of distributed instance method 'pause()' requires it to be '@oneway'}}
  // expected-note@-2:3{{use 'try await' to call distributed instance method 'pause()' and wait for its reply}}{{3-9=try await}}
}

// ==== -----------------------------------------------------------------------
// MARK: Generic actor system

distributed actor GenericWorker<S: DistributedActorSystem<any Codable>> {
  typealias ActorSystem = S

  distributed func pause() {}
  // expected-note@-1{{add '@oneway' to 'pause()'}}{{3-3=@oneway }}
}

@available(SwiftStdlib 6.6, *)
func testGenericSystem<S>(_ w: GenericWorker<S>) async throws {
  nowait w.pause()
  // expected-error@-1:3{{'nowait' of distributed instance method 'pause()' requires it to be '@oneway'}}
  // expected-note@-2:3{{use 'try await' to call distributed instance method 'pause()' and wait for its reply}}{{3-9=try await}}

  try await w.pause()
}

// ==== -----------------------------------------------------------------------
// MARK: Protocol requirements

@available(SwiftStdlib 6.6, *)
protocol Pausable: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  distributed func pause()
  // expected-note@-1 3{{add '@oneway' to 'pause()'}}{{3-3=@oneway }}

  @oneway distributed func heartbeat()
}

@available(SwiftStdlib 6.6, *)
func testAny(_ p: any Pausable) async throws {
  nowait p.pause()
  // expected-error@-1:3{{'nowait' of distributed instance method 'pause()' requires it to be '@oneway'}}
  // expected-note@-2:3{{use 'try await' to call distributed instance method 'pause()' and wait for its reply}}{{3-9=try await}}

  try await p.pause()
}

@available(SwiftStdlib 6.6, *)
func testSome(_ p: some Pausable) async throws {
  nowait p.pause()
  // expected-error@-1:3{{'nowait' of distributed instance method 'pause()' requires it to be '@oneway'}}
  // expected-note@-2:3{{use 'try await' to call distributed instance method 'pause()' and wait for its reply}}{{3-9=try await}}
}

@available(SwiftStdlib 6.6, *)
func testGeneric<P: Pausable>(_ p: P) async throws {
  nowait p.pause()
  // expected-error@-1:3{{'nowait' of distributed instance method 'pause()' requires it to be '@oneway'}}
  // expected-note@-2:3{{use 'try await' to call distributed instance method 'pause()' and wait for its reply}}{{3-9=try await}}
}

// ==== -----------------------------------------------------------------------
// MARK: '@Resolvable' protocols

// The stub is declared by the macro; the requirement is the one to mark.
@available(SwiftStdlib 6.6, *)
@Resolvable
protocol Service: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  distributed func stop()
  // expected-note@-1{{add '@oneway' to 'stop()'}}{{3-3=@oneway }}

  @oneway distributed func heartbeat()
}

@available(SwiftStdlib 6.6, *)
func testResolvable(_ s: $Service) async throws {
  nowait s.stop()
  // expected-error@-1:3{{'nowait' of distributed instance method 'stop()' requires it to be '@oneway'}}
  // expected-note@-2:3{{use 'try await' to call distributed instance method 'stop()' and wait for its reply}}{{3-9=try await}}

  try await s.stop()
}
