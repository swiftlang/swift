// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -I %t %S/../Inputs/FakeDistributedActorSystems.swift %s -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_OnewayCalls
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Consecutive 'try nowait' calls from one task to the same distributed actor
// execute in FIFO order, both locally and remotely (R11, P:696).

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

@available(SwiftStdlib 6.6, *)
distributed actor OrderedWorker {
  var events: [Int] = []

  @oneway distributed func record(_ n: Int) {
    events.append(n)
  }

  distributed func snapshot() -> [Int] {
    events
  }
}

@main struct Main {
  static func main() async throws {
    guard #available(SwiftStdlib 6.6, *) else { return }
    let system = FakeRoundtripActorSystem()
    let local = OrderedWorker(actorSystem: system)

    // Local FIFO
    for i in 1...10 {
      try nowait local.record(i)
    }
    var got: [Int] = []
    for _ in 0..<50 {
      got = try await local.snapshot()
      if got.count == 10 { break }
      try await Task.sleep(nanoseconds: 10_000_000)
    }
    assert(got == Array(1...10), "local out of order: \(got)")
    // CHECK: local-fifo-ok
    print("local-fifo-ok")

    // Remote FIFO
    let remote = try OrderedWorker.resolve(id: local.id, using: system)
    for i in 11...20 {
      try nowait remote.record(i)
    }
    for _ in 0..<50 {
      got = try await remote.snapshot()
      if got.count == 20 { break }
      try await Task.sleep(nanoseconds: 10_000_000)
    }
    assert(got == Array(1...20), "remote out of order: \(got)")
    // CHECK: remote-fifo-ok
    print("remote-fifo-ok")
  }
}
