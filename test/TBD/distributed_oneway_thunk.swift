// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Distributed/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -emit-ir -o /dev/null -parse-as-library -module-name OnewayTBD -enable-library-evolution -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -I %t -validate-tbd-against-ir=all %s

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_OnewayCalls

// Validate that TBD lists both the regular async distributed thunk (with Tu)
// and the synchronous oneway distributed thunk (without Tu), as well as
// protocol requirement descriptors and dispatch thunks for both entries.

import Distributed
import FakeDistributedActorSystems

public typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

@available(SwiftStdlib 6.6, *)
public protocol OnewayService: DistributedActor
  where ActorSystem == FakeRoundtripActorSystem {
  @oneway distributed func notify(_ msg: String)
  distributed func status() -> String
}

@available(SwiftStdlib 6.6, *)
public distributed actor ServiceImpl: OnewayService {
  @oneway public distributed func notify(_ msg: String) {}
  public distributed func status() -> String { "ok" }
}
