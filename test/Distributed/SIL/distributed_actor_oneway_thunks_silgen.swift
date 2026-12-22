// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -emit-silgen -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -module-name OnewaySIL -I %t %s > %t/out.sil
// RUN: %FileCheck %s < %t/out.sil
// Verify binary SIL serialization + sil-opt roundtrip of '!distributed_thunk.oneway':
// RUN: %target-swift-frontend -emit-sib -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -module-name OnewaySIL -I %t %s -o %t/out.sib
// RUN: %target-sil-opt -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -I %t %t/out.sib | %FileCheck %s --check-prefix=ROUNDTRIP

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_OnewayCalls

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

@available(SwiftStdlib 6.6, *)
protocol OnewayProto: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  @oneway distributed func ping(_ x: Int)
}

@available(SwiftStdlib 6.6, *)
distributed actor Worker: OnewayProto {
  @oneway distributed func ping(_ x: Int) {}
}

// Regular async thunk: sets isOnewayTarget and calls remoteCallVoid
// CHECK-LABEL: sil hidden [thunk] [distributed]{{.*}} @$s9OnewaySIL6WorkerC4pingyySiYaKFTE : $@convention(method) @async (@sil_sending Int, @guaranteed Worker) -> @error any Error
// CHECK: function_ref @$s11Distributed16RemoteCallTargetV08isOnewayD0Sbvs
// CHECK: remoteCallVoid

// Synchronous oneway thunk: plain nonisolated, not @async, uses regular thunk identifier,
// sets isOnewayTarget, calls remoteCallOneway
// CHECK-LABEL: sil hidden [thunk] [distributed]{{.*}} @$s9OnewaySIL6WorkerC4pingyySiKFTE : $@convention(method) (@sil_sending Int, @guaranteed Worker) -> @error any Error
// CHECK: string_literal utf8 "$s9OnewaySIL6WorkerC4pingyySiYaKFTE"
// CHECK: function_ref @$s11Distributed16RemoteCallTargetV08isOnewayD0Sbvs
// CHECK: remoteCallOneway

// CHECK-LABEL: sil hidden{{.*}} @$s9OnewaySIL10callDirectyyAA6WorkerCYaKF
// CHECK: function_ref @$s9OnewaySIL6WorkerC4pingyySiKFTE
// CHECK: function_ref @$s9OnewaySIL6WorkerC4pingyySiYaKFTE

// CHECK-LABEL: sil hidden{{.*}} @$s9OnewaySIL11callWitnessyyAA0A5Proto_pYaKF
// CHECK: witness_method {{.*}} #OnewayProto.ping!distributed_thunk.oneway
// CHECK: witness_method {{.*}} #OnewayProto.ping!distributed_thunk :

// Witness table has both entries: regular '!distributed_thunk' and '!distributed_thunk.oneway'
// CHECK-LABEL: sil_witness_table hidden Worker: OnewayProto module OnewaySIL {
// CHECK: method #OnewayProto.ping!distributed_thunk:
// CHECK: method #OnewayProto.ping!distributed_thunk.oneway:
// CHECK: }

// ROUNDTRIP-LABEL: sil_witness_table hidden Worker: OnewayProto module OnewaySIL {
// ROUNDTRIP: method #OnewayProto.ping!distributed_thunk:
// ROUNDTRIP: method #OnewayProto.ping!distributed_thunk.oneway:
// ROUNDTRIP: }

@available(SwiftStdlib 6.6, *)
func callDirect(_ w: Worker) async throws {
  try nowait w.ping(1)
  try await w.ping(2)
}

@available(SwiftStdlib 6.6, *)
func callWitness(_ p: any OnewayProto) async throws {
  try nowait p.ping(1)
  try await p.ping(2)
}
