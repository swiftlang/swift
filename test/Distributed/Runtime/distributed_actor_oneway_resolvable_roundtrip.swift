// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -plugin-path %swift-plugin-dir -I %t %S/../Inputs/FakeDistributedActorSystems.swift %s -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_OnewayCalls
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// '@Resolvable' stub '$DistributedWorker' supports 'try nowait' through its
// synchronous oneway thunk (P:943-952).

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

@available(SwiftStdlib 6.6, *)
@Resolvable
protocol DistributedWorker: DistributedActor
  where ActorSystem: DistributedOnewayActorSystem<any Codable> {
  @oneway distributed func stop(_ reason: String)
  distributed func reasons() -> [String]
}

@available(SwiftStdlib 6.6, *)
distributed actor WorkerImpl: DistributedWorker {
  var recorded: [String] = []

  @oneway distributed func stop(_ reason: String) {
    recorded.append(reason)
  }

  distributed func reasons() -> [String] {
    recorded
  }
}

@main struct Main {
  static func main() async throws {
    guard #available(SwiftStdlib 6.6, *) else { return }
    let system = FakeRoundtripActorSystem()
    let impl = WorkerImpl(actorSystem: system)

    let stub = try $DistributedWorker<FakeRoundtripActorSystem>.resolve(id: impl.id, using: system)
    // CHECK: >> remoteCallOneway: {{.*}} onewayTarget: true
    try nowait stub.stop("shutdown")

    var got: [String] = []
    for _ in 0..<50 {
      got = try await stub.reasons()
      if got == ["shutdown"] { break }
      try await Task.sleep(nanoseconds: 10_000_000)
    }
    assert(got == ["shutdown"])
    // CHECK: resolvable-ok
    print("resolvable-ok")
  }
}
