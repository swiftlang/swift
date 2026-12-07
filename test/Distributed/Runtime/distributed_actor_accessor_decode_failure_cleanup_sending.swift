// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeCodableForDistributedTests.swiftmodule -module-name FakeCodableForDistributedTests -target %target-swift-5.7-abi-triple %S/../Inputs/FakeCodableForDistributedTests.swift
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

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

// NOTE: today the runtime cannot decode the parameter types of `sending`
// parameters of a distributed target, so these calls may throw inside
// `executeDistributedTarget` before the accessor runs. The outcome is therefore
// accepted either way; what this test pins down is that compiling the accessor
// works and that nothing is leaked.
//
// `sending` (+1) arguments (direct owned and indirect `@in`) must be consumed
// by the thunk or destroyed by the accessor; this includes the success path and
// the case where a later argument fails to decode.

distributed actor Greeter {
  distributed func owned(_ a: sending Tracked, _ b: Tracked) -> Int { 1 }
  distributed func generic<T: Codable & Sendable>(_ a: T, _ b: sending T, _ c: Tracked) -> Int { 2 }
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
    for f in [nil, 1] as [Int?] {
      await attempt("owned", system, failAt: f) { _ = try await $0.owned(Tracked(1), Tracked(2)) }
    }
    // CHECK: owned failAt=- {{ok|threw}} live=0
    // CHECK: owned failAt=1 {{ok|threw}} live=0
    for f in [nil, 1, 2] as [Int?] {
      await attempt("generic", system, failAt: f) { _ = try await $0.generic(Tracked(1), Tracked(2), Tracked(3)) }
    }
    // CHECK: generic failAt=- {{ok|threw}} live=0
    // CHECK: generic failAt=1 {{ok|threw}} live=0
    // CHECK: generic failAt=2 {{ok|threw}} live=0
  }
}
