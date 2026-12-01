// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -target %target-swift-5.7-abi-triple -j2 -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s
// RUN: %target-build-swift -Xfrontend -enable-sil-opaque-values -module-name main -target %target-swift-5.7-abi-triple -j2 -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-opaque-values.out
// RUN: %target-codesign %t/a-opaque-values.out
// RUN: %target-run %t/a-opaque-values.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed

// rdar://76038845
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// FIXME(distributed): Distributed actors currently have some issues on windows, isRemote always returns false. rdar://82593574
// UNSUPPORTED: OS=windows-msvc

// A distributed actor whose `ActorSystem` is a dependent member type of a
// generic parameter (`Base.ActorSystem`) has no concrete invocation decoder at
// compile time. Make sure the remote call machinery still works end to end:
// the system is the real one, calls on a remote reference go through
// `remoteCall`, arguments are encoded and decoded, and local calls do not.

import Distributed
import FakeDistributedActorSystems

protocol Service: DistributedActor
    where ActorSystem: DistributedActorSystem<any Codable> {
  distributed func fetch(id: Int, label: String) async throws -> String
}

distributed actor RealService: Service {
  typealias ActorSystem = FakeRoundtripActorSystem

  distributed func fetch(id: Int, label: String) -> String {
    "fetched \(label) \(id)"
  }
}

distributed actor Wrapper<Base: Service>: Service {
  typealias ActorSystem = Base.ActorSystem

  let base: Base

  init(_ base: Base) {
    self.base = base
    self.actorSystem = base.actorSystem
  }

  distributed func fetch(id: Int, label: String) async throws -> String {
    print("Wrapper.fetch executing locally")
    return try await "wrapped " + base.fetch(id: id, label: label)
  }

  distributed func echo(_ values: [Int]) -> [Int] {
    print("Wrapper.echo executing locally")
    return values
  }
}

func throughWitness<S: Service>(_ service: S) async throws -> String {
  try await service.fetch(id: 3, label: "witness")
}

func test() async throws {
  let system = FakeRoundtripActorSystem()
  let real = RealService(actorSystem: system)
  let wrapper = Wrapper(real)

  // The actor system of the wrapper is the very system of the base.
  precondition(wrapper.actorSystem === system)

  // A local call does not go through the system at all.
  let local = try await wrapper.fetch(id: 1, label: "local")
  print("local = \(local)")
  // CHECK-NOT: remoteCall: on:main.Wrapper
  // CHECK: Wrapper.fetch executing locally
  // CHECK: local = wrapped fetched local 1

  // A call on a remote reference goes through `remoteCall` with the encoded
  // arguments, and the receiving side decodes them.
  let remote = try Wrapper<RealService>.resolve(id: wrapper.id, using: system)
  let r = try await remote.fetch(id: 2, label: "remote")
  print("remote = \(r)")
  // CHECK: >> remoteCall: on:main.Wrapper<main.RealService>, target:main.Wrapper.fetch(id:label:), invocation:FakeInvocationEncoder(genericSubs: [main.RealService], arguments: [2, "remote"], returnType: Optional(Swift.String), errorType: Optional(Swift.Error)), throwing:Swift.Error, returning:Swift.String
  // CHECK: Wrapper.fetch executing locally
  // CHECK: remote = wrapped fetched remote 2

  let e = try await remote.echo([4, 5, 6])
  print("echo = \(e)")
  // CHECK: >> remoteCall: on:main.Wrapper<main.RealService>, target:main.Wrapper.echo(_:), invocation:FakeInvocationEncoder(genericSubs: [main.RealService], arguments: [{{\[}}4, 5, 6]], returnType: Optional(Swift.Array<Swift.Int>), errorType: nil), throwing:Swift.Never, returning:Swift.Array<Swift.Int>
  // CHECK: Wrapper.echo executing locally
  // CHECK: echo = [4, 5, 6]

  // Through a generic protocol witness on a remote reference.
  let w = try await throughWitness(remote)
  print("witness = \(w)")
  // CHECK: >> remoteCall: on:main.Wrapper<main.RealService>, target:main.Wrapper.fetch(id:label:), invocation:FakeInvocationEncoder(genericSubs: [main.RealService], arguments: [3, "witness"], returnType: Optional(Swift.String), errorType: Optional(Swift.Error)), throwing:Swift.Error, returning:Swift.String
  // CHECK: witness = wrapped fetched witness 3
}

@main struct Main {
  static func main() async {
    try! await test()
  }
}
