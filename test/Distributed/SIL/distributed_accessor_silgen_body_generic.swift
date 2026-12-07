// RUN: %target-swift-emit-silgen %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple | %FileCheck %s
// RUN: %target-swift-emit-silgen %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple | %FileCheck %s --check-prefix=NEG
// RUN: %target-swift-frontend -emit-sil %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -o /dev/null
// RUN: %target-swift-frontend -emit-sil -O %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -o /dev/null
// RUN: %target-swift-frontend -emit-ir %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple | %FileCheck %s --check-prefix=IR

// REQUIRES: concurrency
// REQUIRES: distributed

// With -enable-distributed-silgen-accessors, the body of the accessor of a
// generic distributed thunk has the generic signature of the thunk plus the
// invocation decoder `D`. The IRGen emitted accessor binds the generic
// parameters from the runtime's substitution and witness table buffers.

import Distributed

protocol Named {
  var name: String { get }
}
extension Int: Named { var name: String { "int" } }

distributed actor Box<G: Codable & Sendable & Named> {
  typealias ActorSystem = LocalTestingDistributedActorSystem

  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main3BoxC4pairySSqd___xtYaKSeRd__SERd__AA5NamedRd__lFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : Decodable, τ_0_0 : Encodable, τ_0_0 : Sendable, τ_0_0 : Named><τ_1_0 where τ_1_0 : Decodable, τ_1_0 : Encodable, τ_1_0 : Sendable, τ_1_0 : Named><τ_2_0 where τ_2_0 : DistributedTargetInvocationDecoder> (@inout τ_2_0, Builtin.RawPointer, @guaranteed Box<τ_0_0>) -> @error any Error {
  // CHECK: bb0([[DECODER:%.*]] : $*τ_2_0, [[BUFFER:%.*]] : $Builtin.RawPointer, [[SELF:%.*]] : @guaranteed $Box<τ_0_0>):
  // CHECK:   [[CONCRETE:%.*]] = unchecked_addr_cast [[DECODER]] to $*LocalTestingInvocationDecoder
  // CHECK:   [[U:%.*]] = alloc_stack $τ_1_0
  // CHECK:   try_apply {{%.*}}<τ_1_0>([[U]], {{%.*}})
  // CHECK:   [[G:%.*]] = alloc_stack $τ_0_0
  // CHECK:   try_apply {{%.*}}<τ_0_0>([[G]], {{%.*}}) {{.*}}, normal [[OK1:bb[0-9]+]], error [[ERR1:bb[0-9]+]]
  // CHECK: [[ERR1]]({{%.*}} : @owned $any Error):
  // CHECK-NEXT:   end_borrow
  // CHECK-NEXT:   destroy_addr [[U]]
  // CHECK-NEXT:   dealloc_stack [[G]]
  // CHECK-NEXT:   dealloc_stack [[U]]
  // CHECK: [[OK1]]({{%.*}} : $()):
  // CHECK:   [[THUNK:%.*]] = function_ref @$s4main3BoxC4pairySSqd___xtYaKSeRd__SERd__AA5NamedRd__lFTE
  // CHECK-NEXT:   try_apply [[THUNK]]<τ_0_0, τ_1_0>([[U]], [[G]], [[SELF]])
  // CHECK: } // end sil function '$s4main3BoxC4pairySSqd___xtYaKSeRd__SERd__AA5NamedRd__lFTETwF'
  distributed func pair<U: Codable & Sendable & Named>(_ u: U, _ g: G) -> String { "" }

  // The generic result is initialized indirectly by the thunk
  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main3BoxC4echoyqd__qd__YaKSeRd__SERd__lFTETwF :
  // CHECK:   [[RESULT:%.*]] = pointer_to_address {{%.*}} to [strict] $*τ_1_0
  // CHECK:   try_apply {{%.*}}<τ_0_0, τ_1_0>([[RESULT]], {{%.*}}, {{%.*}})
  // CHECK: } // end sil function '$s4main3BoxC4echoyqd__qd__YaKSeRd__SERd__lFTETwF'
  distributed func echo<U: Codable & Sendable>(_ u: U) -> U { u }
}

// Same-type requirements on generic parameters are not supported yet, IRGen
// emits the accessor.
// NEG-NOT: sameType{{.*}}TETwF
// NEG: sameType{{.*}}TE
// NEG-NOT: sameType{{.*}}TETwF
extension Box where G == Int {
  distributed func sameType(_ g: G) -> Int { g }
}

// A generic actor system: `decodeNextArgument` is called through the witness
// table of `D`.
distributed actor Worker<ActorSystem>
    where ActorSystem: DistributedActorSystem,
          ActorSystem.SerializationRequirement == any Codable {
  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main6WorkerC7genericyqd__qd___SStYaKSeRd__SERd__lFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : DistributedActorSystem, τ_0_0.SerializationRequirement == any Decodable & Encodable><τ_1_0 where τ_1_0 : Decodable, τ_1_0 : Encodable, τ_1_0 : Sendable><τ_2_0 where τ_2_0 : DistributedTargetInvocationDecoder> (@inout τ_2_0, Builtin.RawPointer, @guaranteed Worker<τ_0_0>) -> @error any Error {
  // CHECK: bb0([[DECODER:%.*]] : $*τ_2_0,
  // CHECK:   [[T:%.*]] = alloc_stack $τ_1_0
  // CHECK:   [[DECODE:%.*]] = witness_method $τ_2_0, #DistributedTargetInvocationDecoder.decodeNextArgument
  // CHECK:   try_apply [[DECODE]]<τ_2_0, τ_1_0>([[T]], [[DECODER]])
  // CHECK:   [[S:%.*]] = alloc_stack $String
  // CHECK:   try_apply {{%.*}}<τ_2_0, String>([[S]], [[DECODER]])
  // CHECK: } // end sil function '$s4main6WorkerC7genericyqd__qd___SStYaKSeRd__SERd__lFTETwF'
  distributed func generic<T: Codable & Sendable>(_ t: T, _ s: String) -> T { t }
}

// The witness tables of `G` are fulfilled by the actor, the metadata and the
// witness tables of `U` are loaded from the runtime's buffers: `U` is the
// second key generic parameter, its witness tables follow the three of `G`.
// IR-LABEL: define {{.*}} @"$s4main3BoxC4pairySSqd___xtYaKSeRd__SERd__AA5NamedRd__lFTETF"(ptr swiftasync %0, ptr noalias %1, ptr %2, ptr %3, ptr %4, ptr %5, i64 %6, ptr %7, ptr %8, ptr %9)
// IR: icmp ne i64 %6, 6
// IR: getelementptr inbounds ptr, ptr %4, i64 1
// IR: getelementptr inbounds ptr, ptr %5, i64 3
// IR: getelementptr inbounds ptr, ptr %5, i64 4
// IR: getelementptr inbounds ptr, ptr %5, i64 5
// IR: call {{.*}} @"$s4main3BoxC4pairySSqd___xtYaKSeRd__SERd__AA5NamedRd__lFTETwF"(ptr swiftasync {{%.*}}, ptr noalias %1, ptr %3, ptr %7, ptr %substitution, ptr %8, ptr %witness-table, ptr %witness-table1, ptr %witness-table2, ptr %9)
// IR: }

// The accessor with a same-type requirement is entirely emitted by IRGen
// IR-NOT: sameType{{.*}}TETwF
