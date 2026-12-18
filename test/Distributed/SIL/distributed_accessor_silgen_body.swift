// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift

// RUN: %target-swift-emit-silgen %s -module-name main -enable-experimental-distributed -target %target-swift-5.7-abi-triple | %FileCheck %s
// RUN: %target-swift-emit-silgen %s -module-name main -enable-experimental-distributed -target %target-swift-5.7-abi-triple | %FileCheck %s --check-prefix=GENSIL
// RUN: %target-swift-frontend -emit-sil %s -module-name main -enable-experimental-distributed -target %target-swift-5.7-abi-triple -o /dev/null
// RUN: %target-swift-frontend -emit-sil -O %s -module-name main -enable-experimental-distributed -target %target-swift-5.7-abi-triple -o /dev/null
// RUN: %target-swift-frontend -emit-ir %s -module-name main -enable-experimental-distributed -target %target-swift-5.7-abi-triple | %FileCheck %s --check-prefix=IR
// RUN: %target-swift-frontend -emit-ir %s -module-name main -enable-experimental-distributed -target %target-swift-5.7-abi-triple | %FileCheck %s --check-prefix=IRGEN
// RUN: %target-swift-frontend -emit-ir %s -module-name main -enable-experimental-distributed -target %target-swift-5.7-abi-triple | %FileCheck %s --check-prefix=GENIR
// RUN: %target-swift-emit-silgen -enable-sil-opaque-values %s -module-name main -enable-experimental-distributed -target %target-swift-5.7-abi-triple | %FileCheck %s --check-prefix=OPAQUE
// RUN: %target-swift-frontend -emit-ir -enable-sil-opaque-values %s -module-name main -enable-experimental-distributed -target %target-swift-5.7-abi-triple -o /dev/null
// RUN: %target-swift-frontend -emit-ir -O -enable-sil-opaque-values %s -module-name main -enable-experimental-distributed -target %target-swift-5.7-abi-triple -o /dev/null

// Region based isolation, only the last section of this file is compiled
// RUN: %target-swift-frontend -emit-sil %s -module-name main -D REGION_ISOLATION -I %t -swift-version 6 -enable-experimental-distributed -target %target-swift-5.7-abi-triple -verify -o /dev/null
// RUN: %target-swift-frontend -emit-sil %s -module-name main -D REGION_ISOLATION -I %t -swift-version 5 -strict-concurrency=complete -enable-experimental-distributed -target %target-swift-5.7-abi-triple -verify -o /dev/null

// REQUIRES: concurrency
// REQUIRES: distributed

// SILGen emits the body of the distributed accessor of each distributed thunk.
// The IRGen emitted accessor only calls into it.

import Distributed

#if REGION_ISOLATION

// The accessor body emitted by SILGen passes the arguments it decoded to the
// distributed thunk, whose parameters are all 'sending'. Region based isolation
// must not diagnose that, even if the parameter types are not Sendable.

import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

final class NS: Codable {}

struct NSBox: Codable {
  var ns: NS
}

distributed actor Receiver {
  distributed func take(_ x: NS) {}
  distributed func takeTwo(_ x: NS, _ y: NS) -> Int { 0 }
  distributed func takeBox(_ x: NSBox, _ n: Int) {}
  distributed func give(_ x: NS) -> NS { x }
}

#else

// ==== ------------------------------------------------------------------------
// MARK: Arguments, results and cleanups

final class Bag: Codable, Sendable {}

distributed actor Greeter {
  typealias ActorSystem = LocalTestingDistributedActorSystem

  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s4main7GreeterC6noArgsyyYaKFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : DistributedTargetInvocationDecoder> (@inout τ_0_0, Builtin.RawPointer, @guaranteed Greeter) -> @error any Error {
  // CHECK-NOT: decodeNextArgument
  // CHECK-NOT: pointer_to_address
  // CHECK: [[THUNK:%.*]] = function_ref @$s4main7GreeterC6noArgsyyYaKFTE
  // CHECK: try_apply [[THUNK]](%2)
  // CHECK: } // end sil function '$s4main7GreeterC6noArgsyyYaKFTETwF'
  distributed func noArgs() {}

  // The concrete class decoder of the actor system is borrowed for each
  // decode. Each decode failure destroys the previously decoded arguments,
  // guaranteed arguments are destroyed after the call.
  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s4main7GreeterC10guaranteedyS2S_AA3BagCtYaKFTETwF :
  // CHECK: bb0([[DECODER:%.*]] : $*τ_0_0, [[BUFFER:%.*]] : $Builtin.RawPointer, [[SELF:%.*]] : @guaranteed $Greeter):
  // CHECK:   [[CONCRETE:%.*]] = unchecked_addr_cast [[DECODER]] to $*LocalTestingInvocationDecoder
  // CHECK:   [[A:%.*]] = alloc_stack $String
  // CHECK:   [[D0:%.*]] = load_borrow [[CONCRETE]]
  // CHECK:   [[DECODE0:%.*]] = function_ref @$s11Distributed29LocalTestingInvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF
  // CHECK:   try_apply [[DECODE0]]<String>([[A]], [[D0]]) {{.*}}, normal [[OK0:bb[0-9]+]], error [[ERR0:bb[0-9]+]]
  // CHECK: [[ERR0]]([[E0:%.*]] : @owned $any Error):
  // CHECK-NEXT:   end_borrow [[D0]]
  // CHECK-NEXT:   dealloc_stack [[A]]
  // CHECK-NEXT:   br [[THROW:bb[0-9]+]]([[E0]])
  // CHECK: [[OK0]]({{%.*}} : $()):
  // CHECK-NEXT:   end_borrow [[D0]]
  // CHECK:   [[B:%.*]] = alloc_stack $Bag
  // CHECK:   [[D1:%.*]] = load_borrow [[CONCRETE]]
  // CHECK:   try_apply {{%.*}}<Bag>([[B]], [[D1]]) {{.*}}, normal [[OK1:bb[0-9]+]], error [[ERR1:bb[0-9]+]]
  // CHECK: [[ERR1]]([[E1:%.*]] : @owned $any Error):
  // CHECK-NEXT:   end_borrow [[D1]]
  // CHECK-NEXT:   destroy_addr [[A]]
  // CHECK-NEXT:   dealloc_stack [[B]]
  // CHECK-NEXT:   dealloc_stack [[A]]
  // CHECK-NEXT:   br [[THROW]]([[E1]])
  // CHECK: [[OK1]]({{%.*}} : $()):
  // CHECK-NEXT:   end_borrow [[D1]]
  // CHECK-NEXT:   [[RESULT:%.*]] = pointer_to_address [[BUFFER]] to [strict] $*String
  // CHECK-NEXT:   [[AV:%.*]] = load_borrow [[A]]
  // CHECK-NEXT:   [[BV:%.*]] = load_borrow [[B]]
  // CHECK:   [[THUNK:%.*]] = function_ref @$s4main7GreeterC10guaranteedyS2S_AA3BagCtYaKFTE
  // CHECK-NEXT:   try_apply [[THUNK]]([[AV]], [[BV]], [[SELF]]) {{.*}}, normal [[RET:bb[0-9]+]], error [[TERR:bb[0-9]+]]
  // CHECK: [[TERR]]([[E2:%.*]] : @owned $any Error):
  // CHECK-NEXT:   end_borrow [[BV]]
  // CHECK-NEXT:   end_borrow [[AV]]
  // CHECK-NEXT:   destroy_addr [[B]]
  // CHECK-NEXT:   destroy_addr [[A]]
  // CHECK-NEXT:   dealloc_stack [[B]]
  // CHECK-NEXT:   dealloc_stack [[A]]
  // CHECK-NEXT:   br [[THROW]]([[E2]])
  // CHECK: [[RET]]([[R:%.*]] : @owned $String):
  // CHECK-NEXT:   store [[R]] to [init] [[RESULT]]
  // CHECK-NEXT:   end_borrow [[BV]]
  // CHECK-NEXT:   end_borrow [[AV]]
  // CHECK-NEXT:   destroy_addr [[B]]
  // CHECK-NEXT:   destroy_addr [[A]]
  // CHECK-NEXT:   dealloc_stack [[B]]
  // CHECK-NEXT:   dealloc_stack [[A]]
  // CHECK: return
  // CHECK: [[THROW]]([[E:%.*]] : @owned $any Error):
  // CHECK-NEXT:   throw [[E]]
  // CHECK: } // end sil function '$s4main7GreeterC10guaranteedyS2S_AA3BagCtYaKFTETwF'
  distributed func guaranteed(_ s: String, _ b: Bag) -> String { s }

  // `sending` arguments are passed at +1, the thunk takes ownership of them.
  // They are only destroyed by the accessor if a later decode fails.
  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s4main7GreeterC5ownedyAA3BagCSSn_AFtYaKFTETwF :
  // CHECK:   [[A:%.*]] = alloc_stack $String
  // CHECK:   try_apply {{%.*}}<String>([[A]], {{%.*}})
  // CHECK:   [[B:%.*]] = alloc_stack $Bag
  // CHECK:   try_apply {{%.*}}<Bag>([[B]], {{%.*}}) {{.*}}, error [[ERR1:bb[0-9]+]]
  // CHECK: [[ERR1]]({{%.*}} : @owned $any Error):
  // CHECK-NEXT:   end_borrow
  // CHECK-NEXT:   destroy_addr [[A]]
  // CHECK-NEXT:   dealloc_stack [[B]]
  // CHECK-NEXT:   dealloc_stack [[A]]
  // CHECK:   [[AV:%.*]] = load [take] [[A]]
  // CHECK-NEXT:   [[BV:%.*]] = load_borrow [[B]]
  // CHECK:   try_apply {{%.*}}([[AV]], [[BV]], {{%.*}}) {{.*}}, normal [[RET:bb[0-9]+]], error [[TERR:bb[0-9]+]]
  // CHECK: [[TERR]]({{%.*}} : @owned $any Error):
  // CHECK-NEXT:   end_borrow [[BV]]
  // CHECK-NEXT:   destroy_addr [[B]]
  // CHECK-NEXT:   dealloc_stack [[B]]
  // CHECK-NEXT:   dealloc_stack [[A]]
  // CHECK: [[RET]]({{%.*}} : @owned $Bag):
  // CHECK-NOT: destroy_addr [[A]]
  // CHECK: } // end sil function '$s4main7GreeterC5ownedyAA3BagCSSn_AFtYaKFTETwF'
  //
  // With opaque values, the decoded arguments are owned values, passed
  // directly to the thunk.
  // OPAQUE-LABEL: sil private [distributed_thunk] [ossa] [opaque] @$s4main7GreeterC5ownedyAA3BagCSSn_AFtYaKFTETwF :
  // OPAQUE: bb0({{%.*}} : $*τ_0_0, [[BUFFER:%.*]] : $Builtin.RawPointer, [[SELF:%.*]] : @guaranteed $Greeter):
  // OPAQUE-NOT: alloc_stack
  // OPAQUE:   try_apply {{%.*}}<String>({{%.*}}) {{.*}}, normal [[S_BB:bb[0-9]+]], error
  // OPAQUE: [[S_BB]]([[S:%.*]] : @owned $String):
  // OPAQUE:   try_apply {{%.*}}<Bag>({{%.*}}) {{.*}}, normal [[B_BB:bb[0-9]+]], error [[B_ERR:bb[0-9]+]]
  // OPAQUE: [[B_ERR]]({{%.*}} : @owned $any Error):
  // OPAQUE-NEXT: end_borrow
  // OPAQUE-NEXT: destroy_value [[S]]
  // OPAQUE: [[B_BB]]([[B:%.*]] : @owned $Bag):
  // OPAQUE:   [[RESULT:%.*]] = pointer_to_address [[BUFFER]] to [strict] $*Bag
  // OPAQUE:   try_apply {{%.*}}([[S]], [[B]], [[SELF]]) {{.*}}, normal [[RET:bb[0-9]+]], error [[TERR:bb[0-9]+]]
  // OPAQUE: [[TERR]]({{%.*}} : @owned $any Error):
  // OPAQUE-NEXT: destroy_value [[B]]
  // OPAQUE: [[RET]]([[R:%.*]] : @owned $Bag):
  // OPAQUE-NEXT: store [[R]] to [init] [[RESULT]]
  // OPAQUE-NEXT: destroy_value [[B]]
  // OPAQUE: } // end sil function '$s4main7GreeterC5ownedyAA3BagCSSn_AFtYaKFTETwF'
  distributed func owned(_ s: sending String, _ b: Bag) -> Bag { b }

  // Trivial arguments need no cleanups.
  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s4main7GreeterC7trivialyS2i_SbtYaKFTETwF :
  // CHECK-NOT: destroy_addr
  // CHECK: load [trivial]
  // CHECK: load [trivial]
  // CHECK: store {{%.*}} to [trivial]
  // CHECK-NOT: destroy_addr
  // CHECK: } // end sil function '$s4main7GreeterC7trivialyS2i_SbtYaKFTETwF'
  distributed func trivial(_ x: Int, _ y: Bool) -> Int { x }

  // Generic distributed methods, see the generic section below
  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s4main7GreeterC7genericySixYaKSeRzSERzlFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : Decodable, τ_0_0 : Encodable, τ_0_0 : Sendable><τ_1_0 where τ_1_0 : DistributedTargetInvocationDecoder> (@inout τ_1_0, Builtin.RawPointer, @guaranteed Greeter) -> @error any Error {
  // CHECK: try_apply {{%.*}}<τ_0_0>(
  // CHECK: } // end sil function '$s4main7GreeterC7genericySixYaKSeRzSERzlFTETwF'
  distributed func generic<T: Codable & Sendable>(_ t: T) -> Int { 1 }

  // Distributed computed properties call the distributed thunk of their
  // getter.
  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s4main7GreeterC8computedAA3BagCyYaKFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : DistributedTargetInvocationDecoder> (@inout τ_0_0, Builtin.RawPointer, @guaranteed Greeter) -> @error any Error {
  // CHECK: bb0({{%.*}} : $*τ_0_0, [[BUFFER:%.*]] : $Builtin.RawPointer, [[SELF:%.*]] : @guaranteed $Greeter):
  // CHECK-NOT: decodeNextArgument
  // CHECK:   [[RESULT:%.*]] = pointer_to_address [[BUFFER]] to [strict] $*Bag
  // CHECK:   [[THUNK:%.*]] = function_ref @$s4main7GreeterC8computedAA3BagCyYaKFTE :
  // CHECK:   try_apply [[THUNK]]([[SELF]]) {{.*}}, normal [[RET:bb[0-9]+]], error
  // CHECK: [[RET]]([[R:%.*]] : @owned $Bag):
  // CHECK:   store [[R]] to [init] [[RESULT]]
  // CHECK: } // end sil function '$s4main7GreeterC8computedAA3BagCyYaKFTETwF'
  distributed var computed: Bag { Bag() }
}

// The IRGen emitted accessor is a thin entry point passing the decoder, the
// result buffer, the actor, and the decoder's type metadata and witness
// table to the body.
// IR-LABEL: define {{.*}} @"$s4main7GreeterC7trivialyS2i_SbtYaKFTETF"(ptr swiftasync %0, ptr noalias %1, ptr %2, ptr %3, ptr %4, ptr %5, i64 %6, ptr %7, ptr %8, ptr %9)
// IR-NOT: define
// IR: call {{.*}} @"$s4main7GreeterC7trivialyS2i_SbtYaKFTETwF"(ptr swiftasync {{%.*}}, ptr noalias %1, ptr %3, ptr %7, ptr %8, ptr %9)

// The accessor of the generic method binds `T` from the runtime's
// substitution and witness table buffers.
// IRGEN-LABEL: define {{.*}} @"$s4main7GreeterC7genericySixYaKSeRzSERzlFTETF"(ptr swiftasync %0, ptr noalias %1, ptr %2, ptr %3, ptr %4, ptr %5, i64 %6, ptr %7, ptr %8, ptr %9)
// IRGEN: icmp ne i64 %6, 2
// IRGEN: call {{.*}} @"$s4main7GreeterC7genericySixYaKSeRzSERzlFTETwF"(ptr swiftasync {{%.*}}, ptr noalias %1, ptr %3, ptr %7, ptr %substitution, ptr %8, ptr %witness-table, ptr %witness-table1, ptr %9)

// ==== ------------------------------------------------------------------------
// MARK: Generic distributed methods

// The body of the accessor of a generic distributed thunk has the generic
// signature of the thunk plus the invocation decoder `D`. The IRGen emitted
// accessor binds the generic parameters from the runtime's substitution and
// witness table buffers.

protocol Named {
  var name: String { get }
}
extension Int: Named { var name: String { "int" } }

distributed actor Box<G: Codable & Sendable & Named> {
  typealias ActorSystem = LocalTestingDistributedActorSystem

  // GENSIL-LABEL: sil private [distributed_thunk] [ossa] @$s4main3BoxC4pairySSqd___xtYaKSeRd__SERd__AA5NamedRd__lFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : Decodable, τ_0_0 : Encodable, τ_0_0 : Sendable, τ_0_0 : Named><τ_1_0 where τ_1_0 : Decodable, τ_1_0 : Encodable, τ_1_0 : Sendable, τ_1_0 : Named><τ_2_0 where τ_2_0 : DistributedTargetInvocationDecoder> (@inout τ_2_0, Builtin.RawPointer, @guaranteed Box<τ_0_0>) -> @error any Error {
  // GENSIL: bb0([[DECODER:%.*]] : $*τ_2_0, [[BUFFER:%.*]] : $Builtin.RawPointer, [[SELF:%.*]] : @guaranteed $Box<τ_0_0>):
  // GENSIL:   [[CONCRETE:%.*]] = unchecked_addr_cast [[DECODER]] to $*LocalTestingInvocationDecoder
  // GENSIL:   [[U:%.*]] = alloc_stack $τ_1_0
  // GENSIL:   try_apply {{%.*}}<τ_1_0>([[U]], {{%.*}})
  // GENSIL:   [[G:%.*]] = alloc_stack $τ_0_0
  // GENSIL:   try_apply {{%.*}}<τ_0_0>([[G]], {{%.*}}) {{.*}}, normal [[OK1:bb[0-9]+]], error [[ERR1:bb[0-9]+]]
  // GENSIL: [[ERR1]]({{%.*}} : @owned $any Error):
  // GENSIL-NEXT:   end_borrow
  // GENSIL-NEXT:   destroy_addr [[U]]
  // GENSIL-NEXT:   dealloc_stack [[G]]
  // GENSIL-NEXT:   dealloc_stack [[U]]
  // GENSIL: [[OK1]]({{%.*}} : $()):
  // GENSIL:   [[THUNK:%.*]] = function_ref @$s4main3BoxC4pairySSqd___xtYaKSeRd__SERd__AA5NamedRd__lFTE
  // GENSIL-NEXT:   try_apply [[THUNK]]<τ_0_0, τ_1_0>([[U]], [[G]], [[SELF]])
  // GENSIL: } // end sil function '$s4main3BoxC4pairySSqd___xtYaKSeRd__SERd__AA5NamedRd__lFTETwF'
  distributed func pair<U: Codable & Sendable & Named>(_ u: U, _ g: G) -> String { "" }

  // The generic result is initialized indirectly by the thunk
  // GENSIL-LABEL: sil private [distributed_thunk] [ossa] @$s4main3BoxC4echoyqd__qd__YaKSeRd__SERd__lFTETwF :
  // GENSIL:   [[RESULT:%.*]] = pointer_to_address {{%.*}} to [strict] $*τ_1_0
  // GENSIL:   try_apply {{%.*}}<τ_0_0, τ_1_0>([[RESULT]], {{%.*}}, {{%.*}})
  // GENSIL: } // end sil function '$s4main3BoxC4echoyqd__qd__YaKSeRd__SERd__lFTETwF'
  distributed func echo<U: Codable & Sendable>(_ u: U) -> U { u }
}

// Generic parameters made concrete by a same-type requirement are not key
// arguments, the body only takes the remaining ones
extension Box where G == Int {
  // The thunk is not polymorphic, all of its generic parameters are concrete
  // GENSIL-LABEL: sil private [distributed_thunk] [ossa] @$s4main3BoxCAASiRszrlE8sameTypeyS2iYaKFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 == Int><τ_1_0 where τ_1_0 : DistributedTargetInvocationDecoder> (@inout τ_1_0, Builtin.RawPointer, @guaranteed Box<Int>) -> @error any Error {
  // GENSIL:   try_apply {{%.*}}<Int>(
  // GENSIL:   [[THUNK:%.*]] = function_ref @$s4main3BoxCAASiRszrlE8sameTypeyS2iYaKFTE :
  // GENSIL-NEXT:   try_apply [[THUNK]]({{%.*}}, {{%.*}})
  // GENSIL: } // end sil function '$s4main3BoxCAASiRszrlE8sameTypeyS2iYaKFTETwF'
  distributed func sameType(_ g: G) -> Int { g }

  // GENSIL-LABEL: sil private [distributed_thunk] [ossa] @$s4main3BoxCAASiRszrlE15sameTypeGenericyqd__qd___SitYaKSeRd__SERd__lFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 == Int><τ_1_0 where τ_1_0 : Decodable, τ_1_0 : Encodable, τ_1_0 : Sendable><τ_2_0 where τ_2_0 : DistributedTargetInvocationDecoder> (@inout τ_2_0, Builtin.RawPointer, @guaranteed Box<Int>) -> @error any Error {
  // GENSIL:   [[U:%.*]] = alloc_stack $τ_1_0
  // GENSIL:   try_apply {{%.*}}<τ_1_0>([[U]], {{%.*}})
  // GENSIL:   [[G:%.*]] = alloc_stack $Int
  // GENSIL:   try_apply {{%.*}}<Int>([[G]], {{%.*}})
  // GENSIL:   [[THUNK:%.*]] = function_ref @$s4main3BoxCAASiRszrlE15sameTypeGenericyqd__qd___SitYaKSeRd__SERd__lFTE :
  // GENSIL-NEXT:   try_apply [[THUNK]]<Int, τ_1_0>({{%.*}}, [[U]], {{%.*}}, {{%.*}})
  // GENSIL: } // end sil function '$s4main3BoxCAASiRszrlE15sameTypeGenericyqd__qd___SitYaKSeRd__SERd__lFTETwF'
  distributed func sameTypeGeneric<U: Codable & Sendable>(_ u: U, _ g: G) -> U { u }
}

class Animal: Codable, @unchecked Sendable {}

// Layout and superclass requirements don't add witness tables
distributed actor Zoo {
  typealias ActorSystem = LocalTestingDistributedActorSystem

  // GENSIL-LABEL: sil private [distributed_thunk] [ossa] @$s4main3ZooC6objectyxxYaKRlzCSeRzSERzlFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : AnyObject, τ_0_0 : Decodable, τ_0_0 : Encodable, τ_0_0 : Sendable><τ_1_0 where τ_1_0 : DistributedTargetInvocationDecoder> (@inout τ_1_0, Builtin.RawPointer, @guaranteed Zoo) -> @error any Error {
  distributed func object<T: AnyObject & Codable & Sendable>(_ t: T) -> T { t }

  // GENSIL-LABEL: sil private [distributed_thunk] [ossa] @$s4main3ZooC6animalyxxYaKAA6AnimalCRbzlFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : Animal><τ_1_0 where τ_1_0 : DistributedTargetInvocationDecoder> (@inout τ_1_0, Builtin.RawPointer, @guaranteed Zoo) -> @error any Error {
  distributed func animal<T: Animal>(_ t: T) -> T { t }
}

// A generic actor system: `decodeNextArgument` is called through the witness
// table of `D`.
distributed actor Worker<ActorSystem>
    where ActorSystem: DistributedActorSystem,
          ActorSystem.SerializationRequirement == any Codable {
  // GENSIL-LABEL: sil private [distributed_thunk] [ossa] @$s4main6WorkerC7genericyqd__qd___SStYaKSeRd__SERd__lFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : DistributedActorSystem, τ_0_0.SerializationRequirement == any Decodable & Encodable><τ_1_0 where τ_1_0 : Decodable, τ_1_0 : Encodable, τ_1_0 : Sendable><τ_2_0 where τ_2_0 : DistributedTargetInvocationDecoder> (@inout τ_2_0, Builtin.RawPointer, @guaranteed Worker<τ_0_0>) -> @error any Error {
  // GENSIL: bb0([[DECODER:%.*]] : $*τ_2_0,
  // GENSIL:   [[T:%.*]] = alloc_stack $τ_1_0
  // GENSIL:   [[DECODE:%.*]] = witness_method $τ_2_0, #DistributedTargetInvocationDecoder.decodeNextArgument
  // GENSIL:   try_apply [[DECODE]]<τ_2_0, τ_1_0>([[T]], [[DECODER]])
  // GENSIL:   [[S:%.*]] = alloc_stack $String
  // GENSIL:   try_apply {{%.*}}<τ_2_0, String>([[S]], [[DECODER]])
  // GENSIL: } // end sil function '$s4main6WorkerC7genericyqd__qd___SStYaKSeRd__SERd__lFTETwF'
  distributed func generic<T: Codable & Sendable>(_ t: T, _ s: String) -> T { t }
}

// The generic environment of a target with a concrete `G` does not have the
// requirement binding `G`, which the runtime could not check
// GENIR: @"distributed generic environment SiRszSeRd__SERd__r__l" = linkonce_odr hidden constant

// The witness tables of `G` are fulfilled by the actor, the metadata and the
// witness tables of `U` are loaded from the runtime's buffers: `U` is the
// second key generic parameter, its witness tables follow the three of `G`.
// GENIR-LABEL: define {{.*}} @"$s4main3BoxC4pairySSqd___xtYaKSeRd__SERd__AA5NamedRd__lFTETF"(ptr swiftasync %0, ptr noalias %1, ptr %2, ptr %3, ptr %4, ptr %5, i64 %6, ptr %7, ptr %8, ptr %9)
// GENIR: icmp ne i64 %6, 6
// GENIR: getelementptr inbounds ptr, ptr %4, i64 1
// GENIR: getelementptr inbounds ptr, ptr %5, i64 3
// GENIR: getelementptr inbounds ptr, ptr %5, i64 4
// GENIR: getelementptr inbounds ptr, ptr %5, i64 5
// GENIR: call {{.*}} @"$s4main3BoxC4pairySSqd___xtYaKSeRd__SERd__AA5NamedRd__lFTETwF"(ptr swiftasync {{%.*}}, ptr noalias %1, ptr %3, ptr %7, ptr %substitution, ptr %8, ptr %witness-table, ptr %witness-table1, ptr %witness-table2, ptr %9)
// GENIR: }

// `G` is concrete, `U` is the only key generic parameter.
// GENIR-LABEL: define {{.*}} @"$s4main3BoxCAASiRszrlE15sameTypeGenericyqd__qd___SitYaKSeRd__SERd__lFTETF"(ptr swiftasync %0, ptr noalias %1, ptr %2, ptr %3, ptr %4, ptr %5, i64 %6, ptr %7, ptr %8, ptr %9)
// GENIR: icmp ne i64 %6, 2
// GENIR: getelementptr inbounds ptr, ptr %4, i64 0
// GENIR: getelementptr inbounds ptr, ptr %5, i64 0
// GENIR: getelementptr inbounds ptr, ptr %5, i64 1
// GENIR: call {{.*}} @"$s4main3BoxCAASiRszrlE15sameTypeGenericyqd__qd___SitYaKSeRd__SERd__lFTETwF"(ptr swiftasync {{%.*}}, ptr noalias %1, ptr %3, ptr %7, ptr %substitution, ptr %8, ptr %witness-table, ptr %witness-table1, ptr %9)
// GENIR: }

#endif
