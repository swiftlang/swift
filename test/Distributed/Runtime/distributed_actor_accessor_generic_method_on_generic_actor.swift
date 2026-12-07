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

struct Empty: Codable, Sendable {}

// Generic method on a generic actor: the accessor must bind <G, U> from the
// runtime's substitution buffer in order, not start at index 0 for U only.

distributed actor Box<G: Codable & Sendable> {
  distributed func pair<U: Codable & Sendable>(_ u: U, _ g: G) -> String {
    "U=\(U.self) G=\(G.self) u=\(u) g=\(g)"
  }
}

@main struct Main {
  static func main() async throws {
    let system = FakeRoundtripActorSystem()
    let local = Box<Tracked>(actorSystem: system)
    let remote = try Box<Tracked>.resolve(id: local.id, using: system)
    print("RESULT: \(try await remote.pair(42, Tracked(2)))")
    // CHECK: RESULT: U=Int G=Tracked u=42 g=Tracked(2)
  }
}
