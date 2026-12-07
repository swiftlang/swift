// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeCodableForDistributedTests.swiftmodule -module-name FakeCodableForDistributedTests -target %target-swift-5.7-abi-triple %S/../Inputs/FakeCodableForDistributedTests.swift
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// Same, with the accessor bodies emitted by SILGen where supported
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -Xfrontend -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-silgen.out
// RUN: %target-codesign %t/a-silgen.out
// RUN: %target-run %t/a-silgen.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed

// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

import Distributed
import FakeDistributedActorSystems
import FakeCodableForDistributedTests

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

final class Tracked: Codable, @unchecked Sendable, CustomStringConvertible {
  nonisolated(unsafe) static var live = 0
  let id: Int
  init(_ id: Int) { self.id = id; Tracked.live += 1 }
  deinit { Tracked.live -= 1 }
  required init(from decoder: Decoder) throws { fatalError("not serialized") }
  func encode(to encoder: Encoder) throws { fatalError("not serialized") }
  var description: String { "Tracked(\(id))" }
}

// Arguments decoded before a failing decode must be destroyed, for guaranteed
// and for `sending` (+1, direct owned and indirect `@in`) parameters.

distributed actor Greeter {
  distributed func guaranteed(_ a: Tracked, _ b: Tracked, _ x: Int) -> Int { x }
  distributed func generic<T: Codable & Sendable>(_ a: T, _ b: T, _ c: Tracked) -> Int { 2 }
  distributed func owned(_ a: sending Tracked, _ b: Tracked) -> Int { 1 }
  distributed func genericSending<T: Codable & Sendable>(_ a: T, _ b: sending T, _ c: Tracked) -> Int { 2 }
}

func attempt(_ name: String, _ system: FakeRoundtripActorSystem, failAt: Int?,
             _ body: (Greeter) async throws -> Void) async {
  FakeInvocationDecoder.failDecodingArgumentAt = failAt
  var outcome = "ok"
  do {
    let local = Greeter(actorSystem: system)
    try await body(try Greeter.resolve(id: local.id, using: system))
  } catch {
    outcome = "threw"
  }
  print("\(name) failAt=\(failAt.map(String.init) ?? "-") \(outcome) live=\(Tracked.live)")
}

@main struct Main {
  static func main() async {
    let system = FakeRoundtripActorSystem()
    for f in [nil, 0, 1, 2] as [Int?] {
      await attempt("guaranteed", system, failAt: f) { _ = try await $0.guaranteed(Tracked(1), Tracked(2), 42) }
    }
    // CHECK: guaranteed failAt=- ok live=0
    // CHECK: guaranteed failAt=0 threw live=0
    // CHECK: guaranteed failAt=1 threw live=0
    // CHECK: guaranteed failAt=2 threw live=0
    for f in [nil, 1, 2] as [Int?] {
      await attempt("generic", system, failAt: f) { _ = try await $0.generic(Tracked(1), Tracked(2), Tracked(3)) }
    }
    // CHECK: generic failAt=- ok live=0
    // CHECK: generic failAt=1 threw live=0
    // CHECK: generic failAt=2 threw live=0
    for f in [nil, 1] as [Int?] {
      await attempt("owned", system, failAt: f) { _ = try await $0.owned(Tracked(1), Tracked(2)) }
    }
    // CHECK: owned failAt=- {{ok|threw}} live=0
    // CHECK: owned failAt=1 {{ok|threw}} live=0
    for f in [nil, 1, 2] as [Int?] {
      await attempt("genericSending", system, failAt: f) { _ = try await $0.genericSending(Tracked(1), Tracked(2), Tracked(3)) }
    }
    // CHECK: genericSending failAt=- {{ok|threw}} live=0
    // CHECK: genericSending failAt=1 {{ok|threw}} live=0
    // CHECK: genericSending failAt=2 {{ok|threw}} live=0
  }
}
