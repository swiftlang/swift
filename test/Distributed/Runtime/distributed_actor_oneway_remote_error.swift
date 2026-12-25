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

// When 'remoteCallOneway' throws synchronously (e.g. transport error),
// 'try nowait' rethrows that error to the caller (P:765-766).

import Distributed
import FakeDistributedActorSystems

struct TransportFailed: Error, Equatable {}

@available(SwiftStdlib 6.6, *)
final class FailingOnewaySystem: DistributedOnewayActorSystem, @unchecked Sendable {
  typealias ActorID = ActorAddress
  typealias InvocationEncoder = FakeInvocationEncoder
  typealias InvocationDecoder = FakeInvocationDecoder
  typealias SerializationRequirement = Codable
  typealias ResultHandler = FakeRoundtripResultHandler

  func resolve<Act>(id: ActorID, as actorType: Act.Type) throws -> Act? where Act: DistributedActor { nil }
  func assignID<Act>(_ actorType: Act.Type) -> ActorID where Act: DistributedActor { ActorAddress(parse: "1") }
  func actorReady<Act>(_ actor: Act) where Act: DistributedActor, Act.ID == ActorID {}
  func resignID(_ id: ActorID) {}
  func makeInvocationEncoder() -> InvocationEncoder { FakeInvocationEncoder() }

  func remoteCall<Act, Err, Res>(
    on actor: Act, target: RemoteCallTarget, invocation: inout InvocationEncoder,
    throwing errorType: Err.Type, returning returnType: Res.Type
  ) async throws -> Res where Act: DistributedActor, Act.ID == ActorID, Err: Error, Res: Codable {
    fatalError("not called")
  }

  func remoteCallVoid<Act, Err>(
    on actor: Act, target: RemoteCallTarget, invocation: inout InvocationEncoder,
    throwing errorType: Err.Type
  ) async throws where Act: DistributedActor, Act.ID == ActorID, Err: Error {
    fatalError("not called")
  }

  func remoteCallOneway<Act>(
    on actor: Act, target: RemoteCallTarget, invocation: inout InvocationEncoder
  ) throws where Act: DistributedActor, Act.ID == ActorID {
    assert(target.isOnewayTarget)
    throw TransportFailed()
  }
}

@available(SwiftStdlib 6.6, *)
distributed actor Worker {
  typealias ActorSystem = FailingOnewaySystem
  @oneway distributed func stop() {
    fatalError("must not execute remotely when remoteCallOneway throws")
  }
}

@main struct Main {
  static func main() throws {
    guard #available(SwiftStdlib 6.6, *) else { return }
    let system = FailingOnewaySystem()
    let remote = try Worker.resolve(id: ActorAddress(parse: "remote"), using: system)
    do {
      try nowait remote.stop()
      fatalError("expected TransportFailed")
    } catch is TransportFailed {
      // CHECK: caught-transport-error
      print("caught-transport-error")
    }
  }
}
