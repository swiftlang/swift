// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeCodableForDistributedTests.swiftmodule -module-name FakeCodableForDistributedTests -target %target-swift-5.7-abi-triple %S/Inputs/FakeCodableForDistributedTests.swift
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -module-name main -emit-irgen -target %target-swift-5.7-abi-triple -I %t %s | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: CPU=x86_64 || CPU=arm64

// A loadable `sending` (+1) parameter of a distributed target used to crash
// IRGen with an invalid bitcast in the accessor.

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeActorSystem

final class Ref: Codable, @unchecked Sendable {
  init() {}
  required init(from decoder: Decoder) throws { fatalError() }
  func encode(to encoder: Encoder) throws {}
}

distributed actor Greeter {
  distributed func owned(_ a: sending Ref, _ b: Ref) -> Int { 1 }
}

// CHECK: define{{.*}} void @"$s4main7GreeterC5owned{{.*}}TETF"
