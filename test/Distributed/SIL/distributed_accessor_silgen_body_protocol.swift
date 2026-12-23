// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-6.0-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-emit-silgen %s -module-name main -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t | %FileCheck %s
// RUN: %target-swift-emit-silgen %s -module-name main -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t | %FileCheck %s --check-prefix=RESOLVABLE
// RUN: %target-swift-frontend -emit-sil -O %s -module-name main -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t -o /dev/null
// RUN: %target-swift-frontend -emit-ir %s -module-name main -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t | %FileCheck %s --check-prefix=IR
// RUN: %target-swift-frontend -emit-ir %s -module-name main -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t | %FileCheck %s --check-prefix=IRREQ
// RUN: %target-swift-frontend -emit-ir %s -module-name main -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t | %FileCheck %s --check-prefix=RESOLVABLE_IR

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_swift_parser

// Accessor bodies of distributed targets declared in protocols, and of targets
// with a `@Resolvable` protocol parameter or result.

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

// ==== ------------------------------------------------------------------------
// MARK: Protocol requirements and protocol extensions

protocol Watcher: DistributedActor where ActorSystem == FakeRoundtripActorSystem {}

// The accessor bodies of protocol requirements are emitted along with the
// protocol. They call the distributed thunk requirement through the witness
// table of `Self`.
protocol Kappa: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s4main5KappaP3genyqd__SiYaKSeRd__SERd__lFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : Kappa><τ_1_0 where τ_1_0 : Decodable, τ_1_0 : Encodable, τ_1_0 : Sendable><τ_2_0 where τ_2_0 : DistributedTargetInvocationDecoder> (@inout τ_2_0, Builtin.RawPointer, @guaranteed τ_0_0) -> @error any Error {
  // CHECK: bb0([[DECODER:%.*]] : $*τ_2_0, [[BUFFER:%.*]] : $Builtin.RawPointer, [[SELF:%.*]] : @guaranteed $τ_0_0):
  // CHECK:   [[DECODE:%.*]] = witness_method $τ_2_0, #DistributedTargetInvocationDecoder.decodeNextArgument
  // CHECK:   try_apply [[DECODE]]<τ_2_0, Int>
  // CHECK:   [[RESULT:%.*]] = pointer_to_address [[BUFFER]] to [strict] $*τ_1_0
  // CHECK:   [[REQ:%.*]] = witness_method $τ_0_0, #Kappa.gen!distributed_thunk
  // CHECK:   try_apply [[REQ]]<τ_0_0, τ_1_0>([[RESULT]], {{%.*}}, [[SELF]])
  // CHECK: } // end sil function '$s4main5KappaP3genyqd__SiYaKSeRd__SERd__lFTETwF'
  distributed func gen<T: Codable & Sendable>(_ i: Int) -> T

  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s4main5KappaP4propSiyYaKFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : Kappa><τ_1_0 where τ_1_0 : DistributedTargetInvocationDecoder> (@inout τ_1_0, Builtin.RawPointer, @guaranteed τ_0_0) -> @error any Error {
  // CHECK:   witness_method $τ_0_0, #Kappa.prop!distributed_thunk!_distributed_getter
  // CHECK: } // end sil function '$s4main5KappaP4propSiyYaKFTETwF'
  distributed var prop: Int { get }
}


// Distributed functions in protocol extensions are generic over `Self`,
// which is bound from the runtime's buffers like any other generic
// parameter. The decoder is not statically known in a protocol context, the
// requirement of `DistributedTargetInvocationDecoder` is called through the
// witness table of `D`.
extension Watcher {
  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s4main7WatcherPAAE4testyqd__Si_qd__tYaKSeRd__SERd__lFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : Watcher><τ_1_0 where τ_1_0 : Decodable, τ_1_0 : Encodable, τ_1_0 : Sendable><τ_2_0 where τ_2_0 : DistributedTargetInvocationDecoder> (@inout τ_2_0, Builtin.RawPointer, @guaranteed τ_0_0) -> @error any Error {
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

  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s4main7WatcherPAAE4nameSSyYaKFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : Watcher><τ_1_0 where τ_1_0 : DistributedTargetInvocationDecoder> (@inout τ_1_0, Builtin.RawPointer, @guaranteed τ_0_0) -> @error any Error {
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

// The entry point binds `Self` to the dynamic type of the actor, and looks up
// its conformance to the protocol at runtime. `T` is bound from the runtime's
// buffers, skipping the slots of `Self`.
// IRREQ-LABEL: define {{.*}} @"$s4main5KappaP3genyqd__SiYaKSeRd__SERd__lFTETF"(ptr swiftasync %0, ptr noalias %1, ptr %2, ptr %3, ptr %4, ptr %5, i64 %6, ptr %7, ptr %8, ptr %9)
// IRREQ: icmp ne i64 %6, 3
// IRREQ: [[SELF_TYPE:%.*]] = call ptr @object_getClass(ptr %7)
// IRREQ: [[T:%.*]] = getelementptr inbounds ptr, ptr %4, i64 1
// IRREQ: [[SELF_WT:%.*]] = call ptr @swift_conformsToProtocol{{(2)?}}(ptr [[SELF_TYPE]], ptr @"$s4main5KappaMp")
// IRREQ: call {{.*}} @"$s4main5KappaP3genyqd__SiYaKSeRd__SERd__lFTETwF"(ptr swiftasync {{%.*}}, ptr noalias %1, ptr %3, ptr %7, ptr [[SELF_TYPE]], ptr %substitution, ptr %8, ptr [[SELF_WT]], ptr %witness-table, ptr %witness-table1, ptr %9)

// ==== ------------------------------------------------------------------------
// MARK: @Resolvable protocols
//
// The body of the accessor of a distributed target with a `@Resolvable`
// protocol parameter or result calls the resolvable proxy adapter thunk of the
// target, which takes and returns the proxy stub type `$P`, like the runtime
// decodes and expects it.

@Resolvable
protocol Greeter: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  distributed func greet(_ g: any Greeter) -> String
  distributed func echo(_ g: any Greeter) -> any Greeter
}

distributed actor GreeterImpl: Greeter {
  // RESOLVABLE-LABEL: sil private [distributed_thunk] [ossa] @$s4main11GreeterImplC5greetySSAA0B0_pYaKFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : DistributedTargetInvocationDecoder> (@inout τ_0_0, Builtin.RawPointer, @guaranteed GreeterImpl) -> @error any Error {
  // RESOLVABLE:   [[ARG:%.*]] = alloc_stack $$Greeter
  // RESOLVABLE:   try_apply {{%.*}}<$Greeter>([[ARG]], {{%.*}})
  // RESOLVABLE:   [[ADAPTER:%.*]] = function_ref @$s4main11GreeterImplC30$distributedProxyAdapter$greetySSAA01$B0CYaKF :
  // RESOLVABLE-NEXT:   try_apply [[ADAPTER]]({{%.*}}, {{%.*}})
  // RESOLVABLE: } // end sil function '$s4main11GreeterImplC5greetySSAA0B0_pYaKFTETwF'
  distributed func greet(_ g: any Greeter) -> String { "" }

  // The result buffer holds a `$Greeter`
  // RESOLVABLE-LABEL: sil private [distributed_thunk] [ossa] @$s4main11GreeterImplC4echoyAA0B0_pAaE_pYaKFTETwF :
  // RESOLVABLE:   [[RESULT:%.*]] = pointer_to_address {{%.*}} to [strict] $*$Greeter
  // RESOLVABLE:   [[ADAPTER:%.*]] = function_ref @$s4main11GreeterImplC29$distributedProxyAdapter$echoyAA01$B0CAFYaKF :
  // RESOLVABLE-NEXT:   try_apply [[ADAPTER]]({{%.*}}, {{%.*}})
  // RESOLVABLE:   store {{%.*}} to [init] [[RESULT]]
  // RESOLVABLE: } // end sil function '$s4main11GreeterImplC4echoyAA0B0_pAaE_pYaKFTETwF'
  distributed func echo(_ g: any Greeter) -> any Greeter { g }
}

// RESOLVABLE_IR-LABEL: define {{.*}} @"$s4main11GreeterImplC5greetySSAA0B0_pYaKFTETF"(
// RESOLVABLE_IR: call {{.*}} @"$s4main11GreeterImplC5greetySSAA0B0_pYaKFTETwF"(
// RESOLVABLE_IR: }
// RESOLVABLE_IR-LABEL: define {{.*}} @"$s4main11GreeterImplC4echoyAA0B0_pAaE_pYaKFTETF"(
// RESOLVABLE_IR: call {{.*}} @"$s4main11GreeterImplC4echoyAA0B0_pAaE_pYaKFTETwF"(
// RESOLVABLE_IR: }
