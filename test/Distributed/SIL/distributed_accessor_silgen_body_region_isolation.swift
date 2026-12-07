// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -emit-sil %s -module-name main -I %t -swift-version 6 -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -verify -o /dev/null
// RUN: %target-swift-frontend -emit-sil %s -module-name main -I %t -swift-version 5 -strict-concurrency=complete -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -verify -o /dev/null
// RUN: %target-swift-frontend -emit-sil %s -module-name main -I %t -swift-version 6 -enable-experimental-distributed -target %target-swift-5.7-abi-triple -verify -o /dev/null

// REQUIRES: concurrency
// REQUIRES: distributed

// The accessor body emitted by SILGen passes the arguments it decoded to the
// distributed thunk, whose parameters are all 'sending'. Region based isolation
// must not diagnose that, even if the parameter types are not Sendable.

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

final class NS: Codable {}

struct NSBox: Codable {
  var ns: NS
}

distributed actor Greeter {
  distributed func take(_ x: NS) {}
  distributed func takeTwo(_ x: NS, _ y: NS) -> Int { 0 }
  distributed func takeBox(_ x: NSBox, _ n: Int) {}
  distributed func give(_ x: NS) -> NS { x }
}
