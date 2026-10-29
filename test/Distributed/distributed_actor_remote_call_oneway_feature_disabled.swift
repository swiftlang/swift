// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.7-abi-triple -I %t 2>&1 %s

// REQUIRES: concurrency
// REQUIRES: distributed

// This test intentionally does NOT enable the 'OnewayCalls' experimental
// feature, to verify the feature-gate diagnostic on '@oneway'.

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

@available(SwiftStdlib 6.6, *)
distributed actor Greeter {
  // Without the experimental feature enabled, the '@oneway' attribute is rejected
  // expected-error@+1:3{{'@oneway' attribute is only valid when experimental feature OnewayCalls is enabled}}
  @oneway distributed func thanks() {}
}
