// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -I %t %s

// REQUIRES: OS=macosx
// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_OnewayCalls

// '@oneway' distributed methods require SwiftStdlib 6.6 availability at the
// declaration site (R23, OQ-4).

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

// expected-note@+1:19{{add '@available' attribute to enclosing distributed actor}}
distributed actor OldActor {
  // expected-error@+2:28{{'@oneway' distributed instance method 'tooOld()' is only available in}}
  // expected-note@+1:28{{add '@available' attribute to enclosing distributed instance method}}
  @oneway distributed func tooOld() {}

  @available(SwiftStdlib 6.6, *)
  @oneway distributed func okOnMethod() {}
}

@available(SwiftStdlib 6.6, *)
distributed actor NewActor {
  @oneway distributed func okOnActor() {}
}
