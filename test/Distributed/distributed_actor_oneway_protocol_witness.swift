// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -I %t %s

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_OnewayCalls

// Protocol witness rules (R16-R20, OQ-11; P:893-913, P:960-975, P:1008-1026).

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

// ==== -----------------------------------------------------------------------
// MARK: '@oneway' requirements on 'any' / 'some' (R16, P:893-913)

@available(SwiftStdlib 6.6, *)
protocol Mailman: DistributedActor where ActorSystem: DistributedOnewayActorSystem {
  @oneway distributed func deliver(_ letter: String)
  // expected-note@+1 2{{add '@oneway' to 'inspect'}}{{3-3=@oneway }}
  distributed func inspect(_ letter: String)
}

@available(SwiftStdlib 6.6, *)
func sendMail(to anyMailman: any Mailman, and someMailman: some Mailman) async throws {
  try nowait anyMailman.deliver("hello")
  try nowait someMailman.deliver("hello")

  try await anyMailman.deliver("hello")
  try await someMailman.deliver("hello")

  try nowait anyMailman.inspect("hello")
  // expected-warning@-1:3{{no calls to throwing functions occur within 'try' expression}}
  // expected-error@-2:7{{'nowait' of distributed instance method 'inspect' requires it to be '@oneway'}}
  // expected-note@-3:7{{use 'await' to call distributed instance method 'inspect' and wait for its reply}}{{7-13=await}}

  nowait someMailman.inspect("hello")
  // expected-error@-1:3{{'nowait' of distributed instance method 'inspect' requires it to be '@oneway'}}
  // expected-note@-2:3{{use 'try await' to call distributed instance method 'inspect' and wait for its reply}}{{3-9=try await}}
}

// Synchronous caller with existential and opaque receiver
@available(SwiftStdlib 6.6, *)
func sendMailSync(to anyMailman: any Mailman, and someMailman: some Mailman) throws {
  try nowait anyMailman.deliver("hello")
  try nowait someMailman.deliver("hello")
}

// ==== -----------------------------------------------------------------------
// MARK: Non-distributed 'async throws' requirement witnessed by '@oneway' (R20)

protocol AsyncDeliverer {
  func deliver(_ letter: String) async throws
}

@available(SwiftStdlib 6.6, *)
distributed actor FastMailman: AsyncDeliverer {
  @oneway distributed func deliver(_ letter: String) {}
}

func testNonDistributedReq(_ d: any AsyncDeliverer) async throws {
  try await d.deliver("hi")

  // expected-error@+1:3{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait d.deliver("hi")
}

// ==== -----------------------------------------------------------------------
// MARK: Plain distributed requirement witnessed by '@oneway' (R18, OQ-11)

// Constrained protocol
@available(SwiftStdlib 6.6, *)
protocol PlainConstrained: DistributedActor where ActorSystem: DistributedOnewayActorSystem {
  distributed func deliver(_ letter: String)
}

@available(SwiftStdlib 6.6, *)
distributed actor ConstrainedWitness: PlainConstrained {
  @oneway distributed func deliver(_ letter: String) {}
}

// Unconstrained protocol (OQ-11: allowed, witness checks its own system)
protocol PlainUnconstrained: DistributedActor {
  distributed func deliver(_ letter: String)
}

@available(SwiftStdlib 6.6, *)
distributed actor UnconstrainedWitness: PlainUnconstrained {
  @oneway distributed func deliver(_ letter: String) {}
}

// ==== -----------------------------------------------------------------------
// MARK: '@oneway' requirement cannot be witnessed by a plain method (R19)

@available(SwiftStdlib 6.6, *)
protocol StrictOneway: DistributedActor where ActorSystem: DistributedOnewayActorSystem {
  // expected-note@+1{{protocol requires function 'deliver' with type '(String) -> ()'}}
  @oneway distributed func deliver(_ letter: String)
}

@available(SwiftStdlib 6.6, *)
// expected-error@+2:19{{type 'PlainWitness' does not conform to protocol 'StrictOneway'}}
// expected-note@+1:19{{add stubs for conformance}}
distributed actor PlainWitness: StrictOneway {
  // expected-note@+1:20{{candidate is not '@oneway', but protocol requirement is}}
  distributed func deliver(_ letter: String) {}
}
