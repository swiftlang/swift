// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -target %target-swift-5.7-abi-triple -enable-experimental-feature NonisolatedDistributedFunctions -j2 -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s --enable-var-scope

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_NonisolatedDistributedFunctions

// rdar://76038845
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// FIXME(distributed): Distributed actors currently have some issues on windows, isRemote always returns false. rdar://82593574
// UNSUPPORTED: OS=windows-msvc

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

distributed actor Service {
  nonisolated(nonsending) distributed func echo(name: String) async -> String {
    "Echo: \(name) (impl on: \(self.id))"
  }

  // Must run on the caller's executor, not hop to the actor or the generic executor.
  nonisolated(nonsending) distributed func assertOnMainActor() async {
    MainActor.preconditionIsolated()
  }

  @concurrent distributed func concurrentEcho(name: String) async -> String {
    "Concurrent echo: \(name) (impl on: \(self.id))"
  }
}

// ==== Test -------------------------------------------------------------------

@MainActor
func test() async throws {
  let system = DefaultDistributedActorSystem()

  let local = Service(actorSystem: system)
  let ref = try Service.resolve(id: local.id, using: system)

  // A local call goes through the thunk's local branch, which runs the
  // 'nonisolated(nonsending)' function on the caller's isolation.
  try await local.assertOnMainActor()
  print("local call stayed on the main actor")
  // CHECK: local call stayed on the main actor

  let reply = try await ref.echo(name: "Caplin")
  // CHECK: > encode argument name:name, value: Caplin
  // CHECK: >> remoteCall
  // CHECK: > decode argument: Caplin
  // CHECK: << onReturn: Echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))
  print("got: \(reply)")
  // CHECK: got: Echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))

  let concurrentReply = try await ref.concurrentEcho(name: "Caplin")
  // CHECK: >> remoteCall
  // CHECK: << onReturn: Concurrent echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))
  print("got: \(concurrentReply)")
  // CHECK: got: Concurrent echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))
}

@main struct Main {
  static func main() async {
    try! await test()
  }
}
