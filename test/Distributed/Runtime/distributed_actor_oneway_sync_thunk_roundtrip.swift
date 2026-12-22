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

// End-to-end roundtrip of '@oneway' distributed methods:
// - local 'try nowait' runs asynchronously on the actor without blocking
// - remote 'try nowait' invokes 'remoteCallOneway' with isOnewayTarget == true
// - remote 'try await' of '@oneway' invokes 'remoteCallVoid' with isOnewayTarget == true
//   and the exact same RemoteCallTarget.identifier
// - remote 'try await' of plain method has isOnewayTarget == false
// - existential 'any P' and optional chain 'w?.stop()' work with 'try nowait'

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

@available(SwiftStdlib 6.6, *)
protocol WorkerProto: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  @oneway distributed func ping(_ tag: String)
}

@available(SwiftStdlib 6.6, *)
distributed actor Worker: WorkerProto {
  var log: [String] = []

  @oneway distributed func ping(_ tag: String) {
    log.append("ping:\(tag)")
  }

  @oneway distributed func pingAsync(_ tag: String) async {
    log.append("pingAsync:\(tag)")
  }

  distributed func barrier() -> [String] {
    log
  }
}

@available(SwiftStdlib 6.6, *)
func callSync(_ worker: Worker, _ proto: any WorkerProto, _ opt: Worker?) throws {
  try nowait worker.ping("sync")
  try nowait proto.ping("existential")
  try nowait opt?.ping("optional")
  let nilWorker: Worker? = nil
  try nowait nilWorker?.ping("skipped")
}

@main struct Main {
  static func main() async throws {
    guard #available(SwiftStdlib 6.6, *) else { return }
    FakeRecipientTargetPrinting.isEnabled = true

    let system = FakeRoundtripActorSystem()
    let local = Worker(actorSystem: system)

    // Local 'try nowait'
    try nowait local.ping("local1")
    try nowait local.pingAsync("local2")
    let localLog = try await local.barrier()
    assert(localLog.contains("ping:local1"))
    assert(localLog.contains("pingAsync:local2"))
    // CHECK: local-ok
    print("local-ok")

    // Remote proxy
    let remote = try Worker.resolve(id: local.id, using: system)

    // Remote 'try nowait' from synchronous context (direct, existential, optional chain)
    // CHECK: >> remoteCallOneway: {{.*}} onewayTarget: true
    // CHECK: >> remoteCallOneway: {{.*}} onewayTarget: true
    // CHECK: >> remoteCallOneway: {{.*}} onewayTarget: true
    try callSync(remote, remote, remote)

    // Remote 'try await' of '@oneway' method -> remoteCallVoid with isOnewayTarget == true
    // CHECK: >> remoteCallVoid:
    // CHECK: >> executeDistributedTarget: {{.*}} target: true
    try await remote.ping("awaited")

    // Wait for queued oneway messages to flush and check remote barrier (plain method -> target: false)
    // CHECK: >> executeDistributedTarget: {{.*}} target: false
    var remoteLog: [String] = []
    for _ in 0..<50 {
      remoteLog = try await remote.barrier()
      if remoteLog.contains("ping:sync") &&
         remoteLog.contains("ping:existential") &&
         remoteLog.contains("ping:optional") &&
         remoteLog.contains("ping:awaited") {
        break
      }
      try await Task.sleep(nanoseconds: 10_000_000)
    }
    assert(remoteLog.contains("ping:sync"))
    assert(remoteLog.contains("ping:existential"))
    assert(remoteLog.contains("ping:optional"))
    assert(!remoteLog.contains("ping:skipped"))
    assert(remoteLog.contains("ping:awaited"))

    // CHECK: remote-ok
    print("remote-ok")
  }
}
