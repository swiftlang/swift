// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -emit-silgen -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -module-name OnewayMangling -I %t %s | %FileCheck %s --check-prefixes=CHECK,PLAIN
// RUN: %target-swift-frontend -emit-silgen -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -D WITH_ATTR -module-name OnewayMangling -I %t %s | %FileCheck %s --check-prefixes=CHECK,ONEWAY

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_OnewayCalls

// '@oneway' does not change the mangled name of the distributed method or its
// regular async distributed thunk (R4, R24).

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

@available(SwiftStdlib 6.6, *)
distributed actor Worker {
#if WITH_ATTR
  @oneway
#endif
  // CHECK-DAG: sil hidden{{.*}} @$s14OnewayMangling6WorkerC4stopyyF : $@convention(method) (@sil_isolated @guaranteed Worker) -> ()
  // CHECK-DAG: sil hidden [thunk] [distributed]{{.*}} @$s14OnewayMangling6WorkerC4stopyyYaKFTE : $@convention(method) @async (@guaranteed Worker) -> @error any Error
  // PLAIN-NOT: @$s14OnewayMangling6WorkerC4stopyyKFTE
  // ONEWAY-DAG: sil hidden [thunk] [distributed]{{.*}} @$s14OnewayMangling6WorkerC4stopyyKFTE : $@convention(method) (@guaranteed Worker) -> @error any Error
  // ONEWAY: string_literal utf8 "$s14OnewayMangling6WorkerC4stopyyYaKFTE"
  distributed func stop() {}
}
