// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -plugin-path %swift-plugin-dir -I %t %s

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_OnewayCalls

// '@oneway' requires the actor system to be known to conform to
// 'DistributedOnewayActorSystem' (R13, R17; P:784-821, P:921-936).

import Distributed
import FakeDistributedActorSystems

// Non-conforming concrete actor system
@available(SwiftStdlib 5.7, *)
struct NotOnewaySystem: DistributedActorSystem {
  typealias ActorID = ActorAddress
  typealias InvocationEncoder = FakeInvocationEncoder
  typealias InvocationDecoder = FakeInvocationDecoder
  typealias SerializationRequirement = Codable
  typealias ResultHandler = FakeRoundtripResultHandler

  func resolve<Act>(id: ActorID, as actorType: Act.Type) throws -> Act? where Act: DistributedActor { nil }
  func assignID<Act>(_ actorType: Act.Type) -> ActorID where Act: DistributedActor { ActorAddress(parse: "") }
  func actorReady<Act>(_ actor: Act) where Act: DistributedActor, Act.ID == ActorID {}
  func resignID(_ id: ActorID) {}
  func makeInvocationEncoder() -> InvocationEncoder { FakeInvocationEncoder() }
  func remoteCall<Act, Err, Res>(on actor: Act, target: RemoteCallTarget, invocation: inout InvocationEncoder, throwing errorType: Err.Type, returning returnType: Res.Type) async throws -> Res where Act: DistributedActor, Act.ID == ActorID, Err: Error, Res: Codable { fatalError() }
  func remoteCallVoid<Act, Err>(on actor: Act, target: RemoteCallTarget, invocation: inout InvocationEncoder, throwing errorType: Err.Type) async throws where Act: DistributedActor, Act.ID == ActorID, Err: Error { fatalError() }
}

// Concrete non-conforming system
@available(SwiftStdlib 6.6, *)
distributed actor BadWorker {
  typealias ActorSystem = NotOnewaySystem

  // expected-error@+1:28{{'@oneway' distributed instance method 'stop()' requires 'BadWorker.ActorSystem' (aka 'NotOnewaySystem') to conform to 'DistributedOnewayActorSystem'}}
  @oneway distributed func stop() {}
}

// Concrete conforming system
@available(SwiftStdlib 6.6, *)
distributed actor GoodWorker {
  typealias ActorSystem = FakeRoundtripActorSystem

  @oneway distributed func stop() {}
}

// Generic actor system constrained to DistributedOnewayActorSystem
@available(SwiftStdlib 6.6, *)
distributed actor GenericWorker<ActorSystem: DistributedOnewayActorSystem<any Codable>> {
  @oneway distributed func stop() {}
}

// Unconstrained generic actor system: error in body, OK in constrained extension
@available(SwiftStdlib 6.6, *)
distributed actor FlexibleWorker<ActorSystem: DistributedActorSystem<any Codable>> {
  // expected-error@+1:28{{'@oneway' distributed instance method 'badStop()' requires the actor system to conform to 'DistributedOnewayActorSystem'}}
  @oneway distributed func badStop() {}
}

@available(SwiftStdlib 6.6, *)
extension FlexibleWorker where ActorSystem: DistributedOnewayActorSystem {
  @oneway distributed func stop() {}
}

// Protocol without constraint (P:921-925)
@available(SwiftStdlib 6.6, *)
protocol BadMailman: DistributedActor {
  // expected-error@+1:28{{'@oneway' distributed instance method 'deliver' requires the actor system to conform to 'DistributedOnewayActorSystem'}}
  @oneway distributed func deliver(_ letter: String)
}

// Protocol with constraint (P:928-936)
@available(SwiftStdlib 6.6, *)
protocol OkMailman: DistributedActor where ActorSystem: DistributedOnewayActorSystem {
  @oneway distributed func deliver(_ letter: String)
}

// '@Resolvable' protocol with constraint (P:813-819)
@available(SwiftStdlib 6.6, *)
@Resolvable
protocol ResolvableWorker: DistributedActor
  where ActorSystem: DistributedOnewayActorSystem<any Codable> {
  @oneway distributed func stop()
}
