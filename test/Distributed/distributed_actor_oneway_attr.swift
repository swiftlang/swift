// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -I %t %s

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_OnewayCalls

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

// ==== -----------------------------------------------------------------------
// MARK: Valid '@oneway' distributed methods

@available(SwiftStdlib 6.6, *)
distributed actor Worker {
  @oneway distributed func stop() {}
  @oneway distributed func log(_ message: String) async {}
  @oneway distributed func explicitVoid() -> Void {}
  @oneway distributed func nonThrowingTyped() throws(Never) {}
}

@available(SwiftStdlib 6.6, *)
protocol DistributedWorker: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  @oneway distributed func stop()
  @oneway distributed func log(_ message: String) async
}

// ==== -----------------------------------------------------------------------
// MARK: Invalid declaration positions (R2)

actor LocalActor {
  // expected-error@+1:3{{'@oneway' can only be applied to a distributed method}}
  @oneway func test() {}

  // expected-error@+1:3{{'@oneway' can only be applied to a distributed method}}
  @oneway func testAsync() async {}
}

@MainActor
// expected-error@+1:1{{'@oneway' can only be applied to a distributed method}}
@oneway func mainActorFunc() {}

// expected-error@+1:1{{'@oneway' can only be applied to a distributed method}}
@oneway func freeFunc() {}

// expected-error@+1:1{{'@oneway' can only be applied to a distributed method}}
@oneway func isolatedParamFunc(_ a: isolated LocalActor) {}

protocol NonDistributedProto: Actor {
  // expected-error@+1:3{{'@oneway' can only be applied to a distributed method}}
  @oneway func test()
}

@available(SwiftStdlib 6.6, *)
distributed actor InvalidMembers {
  // Non-distributed method on a distributed actor
  // expected-error@+1:3{{'@oneway' can only be applied to a distributed method}}
  @oneway func pause() {}

  // expected-error@+1:3{{'@oneway' can only be applied to a distributed method}}
  @oneway nonisolated func helper() {}

  // expected-error@+1:3{{'@oneway' can only be applied to a distributed method}}
  @oneway static func staticHelper() {}

  // 'distributed var' properties are rejected
  // expected-error@+1:3{{'@oneway' can only be applied to a distributed method}}
  @oneway distributed var status: String { "ok" }

  // expected-error@+1:3{{'@oneway' can only be applied to a distributed method}}
  @oneway distributed var refresh: Void { () }
}

// ==== -----------------------------------------------------------------------
// MARK: Invalid signatures (R3)

@available(SwiftStdlib 6.6, *)
distributed actor BadSignatures {
  // expected-error@+1:3{{'@oneway' distributed instance method 'count()' must return 'Void'}}
  @oneway distributed func count() -> Int { 0 }

  // expected-error@+1:3{{'@oneway' distributed instance method 'validate()' must not be 'throws'}}
  @oneway distributed func validate() throws {}

  // expected-error@+1:3{{'@oneway' distributed instance method 'validateAsync()' must not be 'throws'}}
  @oneway distributed func validateAsync() async throws {}
}

// ==== -----------------------------------------------------------------------
// MARK: Function types and redeclarations (R4, R5)

// expected-error@+1:16{{attribute can only be applied to declarations, not types}}
let callback: @oneway (Int) -> Void = { _ in }

@available(SwiftStdlib 6.6, *)
distributed actor WorkQueue {
  // expected-note@+1{{'flush()' previously declared here}}
  distributed func flush() {}
  // expected-error@+1:28{{invalid redeclaration of 'flush()'}}
  @oneway distributed func flush() {}
}

// ==== -----------------------------------------------------------------------
// MARK: Protocol witness rules (R18, R19)

@available(SwiftStdlib 6.6, *)
protocol OnewayProtocol: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  // expected-note@+1{{protocol requires function 'stop()' with type '() -> ()'}}
  @oneway distributed func stop()
  distributed func inspect()
}

// Plain witness cannot satisfy a '@oneway' requirement (R19)
@available(SwiftStdlib 6.6, *)
// expected-error@+2:19{{type 'BadConformant' does not conform to protocol 'OnewayProtocol'}}
// expected-note@+1:19{{add stubs for conformance}}
distributed actor BadConformant: OnewayProtocol {
  // expected-note@+1:20{{candidate is not '@oneway', but protocol requirement is}}
  distributed func stop() {}
  distributed func inspect() {}
}

// '@oneway' witness CAN satisfy a non-'@oneway' requirement (R18)
@available(SwiftStdlib 6.6, *)
distributed actor GoodConformant: OnewayProtocol {
  @oneway distributed func stop() {}
  @oneway distributed func inspect() {}
}
