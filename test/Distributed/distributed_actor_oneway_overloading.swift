// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -I %t %s

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_OnewayCalls

// Overload preference (R6, OQ-1; P:628-649):
// 'nowait' prefers the '@oneway' overload; 'await' prefers the non-'@oneway' one.

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

struct Summary: Codable, Sendable {
  let count: Int
}

@available(SwiftStdlib 6.6, *)
distributed actor WorkQueue {
  distributed func stop() -> Summary { Summary(count: 0) }
  @oneway distributed func stop() {}
}

@available(SwiftStdlib 6.6, *)
func testOverloads(_ queue: WorkQueue) async throws {
  // 'nowait' picks '@oneway distributed func stop()'
  try nowait queue.stop()

  // 'await' picks 'distributed func stop() -> Summary'
  let summary: Summary = try await queue.stop()
  _ = summary
}
