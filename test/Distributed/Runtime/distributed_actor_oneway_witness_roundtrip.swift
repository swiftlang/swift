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

// R18: A '@oneway' witness may satisfy a non-'@oneway' distributed requirement.
// - 'try await' via 'any PlainProto' dispatches to the concrete actor's regular
//   thunk -> isOnewayTarget == true.
// - 'try await' via '$PlainProto' stub dispatches to the stub's regular thunk
//   (requirement is not '@oneway') -> isOnewayTarget == false.
// - 'try nowait' on the concrete actor uses the oneway thunk -> isOnewayTarget == true.

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

@available(SwiftStdlib 6.6, *)
@Resolvable
protocol PlainProto: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  distributed func notify(_ msg: String)
  distributed func messages() -> [String]
}

@available(SwiftStdlib 6.6, *)
distributed actor OnewayImpl: PlainProto {
  var msgs: [String] = []

  @oneway distributed func notify(_ msg: String) {
    msgs.append(msg)
  }

  distributed func messages() -> [String] {
    msgs
  }
}

@main struct Main {
  static func main() async throws {
    guard #available(SwiftStdlib 6.6, *) else { return }
    FakeRecipientTargetPrinting.isEnabled = true

    let system = FakeRoundtripActorSystem()
    let impl = OnewayImpl(actorSystem: system)
    let remoteConcrete = try OnewayImpl.resolve(id: impl.id, using: system)

    // Via 'any PlainProto' -> concrete thunk -> target: true
    let anyP: any PlainProto = remoteConcrete
    // CHECK: >> executeDistributedTarget: {{.*}} target: true
    try await anyP.notify("via-any")

    // Via '$PlainProto' stub -> stub thunk -> target: false
    let stub = try $PlainProto.resolve(id: impl.id, using: system)
    // CHECK: >> executeDistributedTarget: {{.*}} target: false
    try await stub.notify("via-stub")

    // Via concrete 'try nowait' -> oneway thunk -> remoteCallOneway, onewayTarget: true
    // CHECK: >> remoteCallOneway: {{.*}} onewayTarget: true
    try nowait remoteConcrete.notify("via-nowait")

    var msgs: [String] = []
    for _ in 0..<50 {
      msgs = try await remoteConcrete.messages()
      if msgs.count == 3 { break }
      try await Task.sleep(nanoseconds: 10_000_000)
    }
    assert(msgs == ["via-any", "via-stub", "via-nowait"], "got: \(msgs)")
    // CHECK: witness-ok
    print("witness-ok")
  }
}
