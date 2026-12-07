// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-emit-silgen %s -module-name main -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -I %t | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -O %s -module-name main -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -I %t -o /dev/null
// RUN: %target-swift-frontend -emit-ir %s -module-name main -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -I %t | %FileCheck %s --check-prefix=IR

// REQUIRES: concurrency
// REQUIRES: distributed

// Accessor bodies of distributed targets declared in protocols.

import Distributed
import FakeDistributedActorSystems

protocol Watcher: DistributedActor where ActorSystem == FakeRoundtripActorSystem {}

// Distributed functions in protocol extensions are generic over `Self`,
// which is bound from the runtime's buffers like any other generic
// parameter. The decoder is not statically known in a protocol context, the
// requirement of `DistributedTargetInvocationDecoder` is called through the
// witness table of `D`.
extension Watcher {
  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main7WatcherPAAE4testyqd__Si_qd__tYaKSeRd__SERd__lFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : Watcher><τ_1_0 where τ_1_0 : Decodable, τ_1_0 : Encodable, τ_1_0 : Sendable><τ_2_0 where τ_2_0 : DistributedTargetInvocationDecoder> (@inout τ_2_0, Builtin.RawPointer, @guaranteed τ_0_0) -> @error any Error {
  // CHECK: bb0([[DECODER:%.*]] : $*τ_2_0, [[BUFFER:%.*]] : $Builtin.RawPointer, [[SELF:%.*]] : @guaranteed $τ_0_0):
  // CHECK:   [[I:%.*]] = alloc_stack $Int
  // CHECK:   [[DECODE0:%.*]] = witness_method $τ_2_0, #DistributedTargetInvocationDecoder.decodeNextArgument
  // CHECK:   try_apply [[DECODE0]]<τ_2_0, Int>([[I]], [[DECODER]])
  // CHECK:   [[X:%.*]] = alloc_stack $τ_1_0
  // CHECK:   [[DECODE1:%.*]] = witness_method $τ_2_0, #DistributedTargetInvocationDecoder.decodeNextArgument
  // CHECK:   try_apply [[DECODE1]]<τ_2_0, τ_1_0>([[X]], [[DECODER]])
  // CHECK:   [[RESULT:%.*]] = pointer_to_address [[BUFFER]] to [strict] $*τ_1_0
  // CHECK:   [[IV:%.*]] = load [trivial] [[I]]
  // CHECK:   [[THUNK:%.*]] = function_ref @$s4main7WatcherPAAE4testyqd__Si_qd__tYaKSeRd__SERd__lFTE :
  // CHECK:   try_apply [[THUNK]]<τ_0_0, τ_1_0>([[RESULT]], [[IV]], [[X]], [[SELF]])
  // CHECK: } // end sil function '$s4main7WatcherPAAE4testyqd__Si_qd__tYaKSeRd__SERd__lFTETwF'
  distributed func test<X: Codable & Sendable>(_ i: Int, _ x: X) -> X { x }

  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main7WatcherPAAE4nameSSyYaKFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : Watcher><τ_1_0 where τ_1_0 : DistributedTargetInvocationDecoder> (@inout τ_1_0, Builtin.RawPointer, @guaranteed τ_0_0) -> @error any Error {
  // CHECK:   [[THUNK:%.*]] = function_ref @$s4main7WatcherPAAE4nameSSyYaKFTE :
  // CHECK:   try_apply [[THUNK]]<τ_0_0>(%2)
  // CHECK: } // end sil function '$s4main7WatcherPAAE4nameSSyYaKFTETwF'
  distributed var name: String { "watcher" }
}

distributed actor W: Watcher {}

// The entry point binds `Self` and `X` from the runtime's buffers.
// IR-LABEL: define {{.*}} @"$s4main7WatcherPAAE4testyqd__Si_qd__tYaKSeRd__SERd__lFTETF"(ptr swiftasync %0, ptr noalias %1, ptr %2, ptr %3, ptr %4, ptr %5, i64 %6, ptr %7, ptr %8, ptr %9)
// IR: icmp ne i64 %6, 3
// IR: call {{.*}} @"$s4main7WatcherPAAE4testyqd__Si_qd__tYaKSeRd__SERd__lFTETwF"(ptr swiftasync {{%.*}}, ptr noalias %1, ptr %3, ptr %7, ptr %substitution, ptr %substitution1, ptr %8, ptr %witness-table, ptr %witness-table2, ptr %witness-table3, ptr %9)
