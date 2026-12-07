// RUN: %target-swift-emit-silgen %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple | %FileCheck %s
// RUN: %target-swift-emit-silgen %s -module-name main -enable-experimental-distributed -target %target-swift-5.7-abi-triple | %FileCheck %s --check-prefix=OFF
// RUN: %target-swift-frontend -emit-sil %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -o /dev/null
// RUN: %target-swift-frontend -emit-sil -O %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -o /dev/null
// RUN: %target-swift-frontend -emit-ir %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple | %FileCheck %s --check-prefix=IR
// RUN: %target-swift-frontend -emit-ir %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple | %FileCheck %s --check-prefix=IRGEN
// RUN: %target-swift-emit-silgen -enable-sil-opaque-values %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple | %FileCheck %s --check-prefix=OPAQUE
// RUN: %target-swift-frontend -emit-ir -enable-sil-opaque-values %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -o /dev/null
// RUN: %target-swift-frontend -emit-ir -O -enable-sil-opaque-values %s -module-name main -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -o /dev/null

// REQUIRES: concurrency
// REQUIRES: distributed

// With -enable-distributed-silgen-accessors, SILGen emits the body of the
// distributed accessor of each supported distributed thunk. The IRGen emitted
// accessor only calls into it.

import Distributed

// OFF-NOT: TETwF

final class Box: Codable, Sendable {}

distributed actor Greeter {
  typealias ActorSystem = LocalTestingDistributedActorSystem

  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main7GreeterC6noArgsyyYaKFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : DistributedTargetInvocationDecoder> (@inout τ_0_0, Builtin.RawPointer, @guaranteed Greeter) -> @error any Error {
  // CHECK-NOT: decodeNextArgument
  // CHECK-NOT: pointer_to_address
  // CHECK: [[THUNK:%.*]] = function_ref @$s4main7GreeterC6noArgsyyYaKFTE
  // CHECK: try_apply [[THUNK]](%2)
  // CHECK: } // end sil function '$s4main7GreeterC6noArgsyyYaKFTETwF'
  distributed func noArgs() {}

  // The concrete class decoder of the actor system is borrowed for each
  // decode. Each decode failure destroys the previously decoded arguments,
  // guaranteed arguments are destroyed after the call.
  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main7GreeterC10guaranteedyS2S_AA3BoxCtYaKFTETwF :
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
  // CHECK:   [[B:%.*]] = alloc_stack $Box
  // CHECK:   [[D1:%.*]] = load_borrow [[CONCRETE]]
  // CHECK:   try_apply {{%.*}}<Box>([[B]], [[D1]]) {{.*}}, normal [[OK1:bb[0-9]+]], error [[ERR1:bb[0-9]+]]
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
  // CHECK:   [[THUNK:%.*]] = function_ref @$s4main7GreeterC10guaranteedyS2S_AA3BoxCtYaKFTE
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
  // CHECK: } // end sil function '$s4main7GreeterC10guaranteedyS2S_AA3BoxCtYaKFTETwF'
  distributed func guaranteed(_ s: String, _ b: Box) -> String { s }

  // `sending` arguments are passed at +1, the thunk takes ownership of them.
  // They are only destroyed by the accessor if a later decode fails.
  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main7GreeterC5ownedyAA3BoxCSSn_AFtYaKFTETwF :
  // CHECK:   [[A:%.*]] = alloc_stack $String
  // CHECK:   try_apply {{%.*}}<String>([[A]], {{%.*}})
  // CHECK:   [[B:%.*]] = alloc_stack $Box
  // CHECK:   try_apply {{%.*}}<Box>([[B]], {{%.*}}) {{.*}}, error [[ERR1:bb[0-9]+]]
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
  // CHECK: [[RET]]({{%.*}} : @owned $Box):
  // CHECK-NOT: destroy_addr [[A]]
  // CHECK: } // end sil function '$s4main7GreeterC5ownedyAA3BoxCSSn_AFtYaKFTETwF'
  //
  // With opaque values, the decoded arguments are owned values, passed
  // directly to the thunk.
  // OPAQUE-LABEL: sil private [distributed] [ossa] [opaque] @$s4main7GreeterC5ownedyAA3BoxCSSn_AFtYaKFTETwF :
  // OPAQUE: bb0({{%.*}} : $*τ_0_0, [[BUFFER:%.*]] : $Builtin.RawPointer, [[SELF:%.*]] : @guaranteed $Greeter):
  // OPAQUE-NOT: alloc_stack
  // OPAQUE:   try_apply {{%.*}}<String>({{%.*}}) {{.*}}, normal [[S_BB:bb[0-9]+]], error
  // OPAQUE: [[S_BB]]([[S:%.*]] : @owned $String):
  // OPAQUE:   try_apply {{%.*}}<Box>({{%.*}}) {{.*}}, normal [[B_BB:bb[0-9]+]], error [[B_ERR:bb[0-9]+]]
  // OPAQUE: [[B_ERR]]({{%.*}} : @owned $any Error):
  // OPAQUE-NEXT: end_borrow
  // OPAQUE-NEXT: destroy_value [[S]]
  // OPAQUE: [[B_BB]]([[B:%.*]] : @owned $Box):
  // OPAQUE:   [[RESULT:%.*]] = pointer_to_address [[BUFFER]] to [strict] $*Box
  // OPAQUE:   try_apply {{%.*}}([[S]], [[B]], [[SELF]]) {{.*}}, normal [[RET:bb[0-9]+]], error [[TERR:bb[0-9]+]]
  // OPAQUE: [[TERR]]({{%.*}} : @owned $any Error):
  // OPAQUE-NEXT: destroy_value [[B]]
  // OPAQUE: [[RET]]([[R:%.*]] : @owned $Box):
  // OPAQUE-NEXT: store [[R]] to [init] [[RESULT]]
  // OPAQUE-NEXT: destroy_value [[B]]
  // OPAQUE: } // end sil function '$s4main7GreeterC5ownedyAA3BoxCSSn_AFtYaKFTETwF'
  distributed func owned(_ s: sending String, _ b: Box) -> Box { b }

  // Trivial arguments need no cleanups.
  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main7GreeterC7trivialyS2i_SbtYaKFTETwF :
  // CHECK-NOT: destroy_addr
  // CHECK: load [trivial]
  // CHECK: load [trivial]
  // CHECK: store {{%.*}} to [trivial]
  // CHECK-NOT: destroy_addr
  // CHECK: } // end sil function '$s4main7GreeterC7trivialyS2i_SbtYaKFTETwF'
  distributed func trivial(_ x: Int, _ y: Bool) -> Int { x }

  // Generic distributed methods, see distributed_accessor_silgen_body_generic.swift
  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main7GreeterC7genericySixYaKSeRzSERzlFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : Decodable, τ_0_0 : Encodable, τ_0_0 : Sendable><τ_1_0 where τ_1_0 : DistributedTargetInvocationDecoder> (@inout τ_1_0, Builtin.RawPointer, @guaranteed Greeter) -> @error any Error {
  // CHECK: try_apply {{%.*}}<τ_0_0>(
  // CHECK: } // end sil function '$s4main7GreeterC7genericySixYaKSeRzSERzlFTETwF'
  distributed func generic<T: Codable & Sendable>(_ t: T) -> Int { 1 }

  // Distributed computed properties call the distributed thunk of their
  // getter.
  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main7GreeterC8computedAA3BoxCyYaKFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : DistributedTargetInvocationDecoder> (@inout τ_0_0, Builtin.RawPointer, @guaranteed Greeter) -> @error any Error {
  // CHECK: bb0({{%.*}} : $*τ_0_0, [[BUFFER:%.*]] : $Builtin.RawPointer, [[SELF:%.*]] : @guaranteed $Greeter):
  // CHECK-NOT: decodeNextArgument
  // CHECK:   [[RESULT:%.*]] = pointer_to_address [[BUFFER]] to [strict] $*Box
  // CHECK:   [[THUNK:%.*]] = function_ref @$s4main7GreeterC8computedAA3BoxCyYaKFTE :
  // CHECK:   try_apply [[THUNK]]([[SELF]]) {{.*}}, normal [[RET:bb[0-9]+]], error
  // CHECK: [[RET]]([[R:%.*]] : @owned $Box):
  // CHECK:   store [[R]] to [init] [[RESULT]]
  // CHECK: } // end sil function '$s4main7GreeterC8computedAA3BoxCyYaKFTETwF'
  distributed var computed: Box { Box() }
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
