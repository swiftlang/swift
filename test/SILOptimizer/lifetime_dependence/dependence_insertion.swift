// RUN: %target-swift-frontend %s -emit-sil \
// RUN:   -Xllvm -sil-print-after=lifetime-dependence-insertion \
// RUN:   -enable-builtin-module \
// RUN:   -sil-verify-all \
// RUN:   -module-name test \
// RUN:   -define-availability "Span 0.1:macOS 9999, iOS 9999, watchOS 9999, tvOS 9999, visionOS 9999" \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -enable-experimental-feature AddressableParameters \
// RUN:   -enable-experimental-feature AddressableTypes \
// RUN:   -o /dev/null 2>&1 | %FileCheck %s

// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_feature_AddressableParameters
// REQUIRES: swift_feature_AddressableTypes

import Builtin

struct BV : ~Escapable {
  let p: UnsafeRawPointer
  let i: Int

  @_lifetime(borrow p)
  init(_ p: UnsafeRawPointer, _ i: Int) {
    self.p = p
    self.i = i
  }
}

struct NC : ~Copyable {
  let p: UnsafeRawPointer
  let i: Int

  // Requires a borrow.
  @_lifetime(borrow self)
  borrowing func getBV() -> BV {
    BV(p, i)
  }
}

public class C {
  var i: Int = 42
}

@_silgen_name("use")
func use(_ o : borrowing BV)

// =============================================================================
// Basic pointer dependencies
// =============================================================================

// CHECK-LABEL: sil hidden [ossa] @$s4test13bv_borrow_var1p1iySV_SitF : $@convention(thin) (UnsafeRawPointer, Int) -> () {
// CHECK: [[A:%.*]] = begin_access [read] [unknown] %{{.*}}
// CHECK: [[U:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[A]] 
// CHECK: [[L:%.*]] = load [copy] [[U]]
// CHECK: [[R:%.*]] = apply %{{.*}}([[L]]) : $@convention(method) (@guaranteed NC) -> @lifetime(borrow 0) @owned BV
// CHECK: [[M:%.*]] = mark_dependence [unresolved] [[R]] on [[A]]
// CHECK: end_access [[A]]
// CHECK: [[MV:%.*]] = move_value [var_decl] [[M]]
// CHECK: %{{.*}} = apply %{{.*}}([[MV]]) : $@convention(thin) (@guaranteed BV) -> ()
// CHECK-LABEL: } // end sil function '$s4test13bv_borrow_var1p1iySV_SitF'
func bv_borrow_var(p: UnsafeRawPointer, i: Int) {
  var nc = NC(p: p, i: i)
  let bv = nc.getBV()
  use(bv)
}

// LifetimeDependence.Scope needs to see through typed-to-raw pointer conversion.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test18bv_pointer_convert1pAA2BVVSPySiG_tF : $@convention(thin) (UnsafePointer<Int>) -> @lifetime(borrow 0) @owned BV {
// CHECK: bb0(%0 : $UnsafePointer<Int>):
// CHECK: apply %{{.*}}<UnsafePointer<Int>, UnsafeRawPointer>([[RAW:%.*]], %{{.*}}) : $@convention(thin) <τ_0_0, τ_0_1 where τ_0_0 : _Pointer, τ_0_1 : _Pointer> (@in_guaranteed τ_0_0) -> @out τ_0_1
// CHECK: [[RAW:%.*]] = load [trivial] %6
// CHECK: [[BV:%.*]] = apply %13([[RAW]], {{.*}}) : $@convention(method) (UnsafeRawPointer, Int, @thin BV.Type) -> @lifetime(borrow 0) @owned BV
// CHECK: [[MD:%.*]] = mark_dependence [unresolved] [[BV]] on %0
// CHECK: return [[MD]]
// CHECK-LABEL: } // end sil function '$s4test18bv_pointer_convert1pAA2BVVSPySiG_tF'
@_lifetime(borrow p)
func bv_pointer_convert(p: UnsafePointer<Int>) -> BV {
  BV(p, 0)
}

// =============================================================================
// Owned temporaries
// =============================================================================

struct CHolder {
  let c: C
  let p: UnsafeRawPointer

  @_lifetime(borrow self)
  func getBV() -> BV {
    BV(p, 0)
  }
}

func makeOptionalHolder() -> CHolder? { nil }
func makeHolderThrows() throws -> CHolder { fatalError() }
func makePointerAndObject() -> (UnsafeRawPointer, C) { fatalError() }

// The switch_enum that unwraps the Optional consumes it. The dependence is on its payload.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test20bv_force_unwrap_tempyyF : $@convention(thin) () -> () {
// CHECK: switch_enum %{{.*}}, case #Optional.some!enumelt: [[SOME:bb[0-9]+]], case #Optional.none!enumelt: bb{{[0-9]+}}
// CHECK: [[SOME]]([[PAYLOAD:%.*]] : @owned $CHolder):
// CHECK: [[BV:%.*]] = apply %{{.*}}([[PAYLOAD]]) : $@convention(method) (@guaranteed CHolder) -> @lifetime(borrow 0) @owned BV
// CHECK: mark_dependence [unresolved] [[BV]] on [[PAYLOAD]]
// CHECK-LABEL: } // end sil function '$s4test20bv_force_unwrap_tempyyF'
func bv_force_unwrap_temp() {
  use(makeOptionalHolder()!.getBV())
}

// CHECK-LABEL: sil hidden [ossa] @$s4test26bv_force_unwrap_temp_localyyF : $@convention(thin) () -> () {
// CHECK: switch_enum %{{.*}}, case #Optional.some!enumelt: [[SOME:bb[0-9]+]], case #Optional.none!enumelt: bb{{[0-9]+}}
// CHECK: [[SOME]]([[PAYLOAD:%.*]] : @owned $CHolder):
// CHECK: [[BV:%.*]] = apply %{{.*}}([[PAYLOAD]]) : $@convention(method) (@guaranteed CHolder) -> @lifetime(borrow 0) @owned BV
// CHECK: [[DEP:%.*]] = mark_dependence [unresolved] [[BV]] on [[PAYLOAD]]
// CHECK: move_value [var_decl] [[DEP]]
// CHECK-LABEL: } // end sil function '$s4test26bv_force_unwrap_temp_localyyF'
func bv_force_unwrap_temp_local() {
  let bv = makeOptionalHolder()!.getBV()
  use(bv)
}

// The dependence is on the try_apply result.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test16bv_throwing_tempyyKF : $@convention(thin) () -> @error any Error {
// CHECK: try_apply %{{.*}}() : $@convention(thin) () -> (@owned CHolder, @error any Error), normal [[NORMAL:bb[0-9]+]], error bb{{[0-9]+}}
// CHECK: [[NORMAL]]([[HOLDER:%.*]] : @owned $CHolder):
// CHECK: [[BV:%.*]] = apply %{{.*}}([[HOLDER]]) : $@convention(method) (@guaranteed CHolder) -> @lifetime(borrow 0) @owned BV
// CHECK: mark_dependence [unresolved] [[BV]] on [[HOLDER]]
// CHECK-LABEL: } // end sil function '$s4test16bv_throwing_tempyyKF'
func bv_throwing_temp() throws {
  use(try makeHolderThrows().getBV())
}

// The destructure_tuple consumes the tuple. The dependence is on the trivial element.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test24bv_trivial_tuple_elementyyF : $@convention(thin) () -> () {
// CHECK: ([[PTR:%.*]], %{{.*}}) = destructure_tuple
// CHECK: [[BV:%.*]] = apply %{{.*}}([[PTR]], %{{.*}}, %{{.*}}) : $@convention(method) (UnsafeRawPointer, Int, @thin BV.Type) -> @lifetime(borrow 0) @owned BV
// CHECK: mark_dependence [unresolved] [[BV]] on [[PTR]]
// CHECK-LABEL: } // end sil function '$s4test24bv_trivial_tuple_elementyyF'
func bv_trivial_tuple_element() {
  use(BV(makePointerAndObject().0, 0))
}

// =============================================================================
// Builtin.addressOfBorrow
// =============================================================================

// swift-frontend -emit-sil -enable-builtin-module -enable-experimental-feature Lifetimes -enable-experimental-feature AddressableParameters -Xllvm -sil-print-function=test ./dependsOnAddress.swift

import Builtin

struct IntHolder {
  var field: Int
}

struct NERawPointer: ~Escapable {
  var p: Builtin.RawPointer
}

@_lifetime(borrow x)
func pointerDepends(on x: Builtin.RawPointer) -> NERawPointer {
  NERawPointer(p: x)
}

// CHECK-LABEL: sil hidden [ossa] @$s4test0A22BuiltinAddressOfBorrow6holderAA12NERawPointerVAA9IntHolderVz_tF : $@convention(thin) (@inout IntHolder) -> @lifetime(borrow 0) @owned NERawPointer {
// CHECK: bb0(%0 : $*IntHolder):
// CHECK: [[ACCESS:%[0-9]+]] = begin_access [read] [static] %0
// CHECK: [[PTR:%[0-9]+]] = address_to_pointer [stack_protection] %2 to $Builtin.RawPointer
// CHECK: [[NE:%[0-9]+]] = apply %{{.*}}([[PTR]]) : $@convention(thin) (Builtin.RawPointer) -> @lifetime(borrow 0) @owned NERawPointer
// CHECK: mark_dependence [unresolved] [[NE]] on %0
// CHECK-LABEL: } // end sil function '$s4test0A22BuiltinAddressOfBorrow6holderAA12NERawPointerVAA9IntHolderVz_tF'
@_lifetime(&holder)
func testBuiltinAddressOfBorrow(holder: inout IntHolder) -> NERawPointer {
  pointerDepends(on: Builtin.addressOfBorrow(holder))
}

// =============================================================================
// @_addressableForDependencies
// =============================================================================

@available(Span 0.1, *)
public typealias IntSpan = Span<Int>

@available(Span 0.1, *)
protocol IntSpanable {
  @_lifetime(borrow self)
  func getIntSpan() -> IntSpan
}

@available(Span 0.1, *)
public struct Holder: IntSpanable {
  let c: C
  var p: UnsafePointer<Int>

  init(_ c: C) {
    self.c = c
    self.p = UnsafePointer<Int>(bitPattern: 0)!
    withUnsafePointer(to: c.i) {
      self.p = $0
    }
  }

  @_lifetime(borrow self)
  func getIntSpan() -> IntSpan {
    let span = unsafe Span(_unsafeStart: p, count: 1)
    return unsafe _overrideLifetime(span, borrowing: self)
  }
}

@available(Span 0.1, *)
@_addressableForDependencies
public struct InlineHolder: IntSpanable {
  var i: Int
  var c: C

  init(_ c: C) {
    self.c = c
    self.i = c.i
  }

  @_lifetime(borrow self)
  func getIntSpan() -> IntSpan {
    let a = Builtin.addressOfBorrow(self)
    let address = unsafe UnsafePointer<Int>(a)
    let span = unsafe Span(_unsafeStart: address, count: 1)
    return unsafe _overrideLifetime(span, borrowing: self)
  }
}

// 'some Spanable' is AddressableForDependencies.
@available(Span 0.1, *)
@_lifetime(borrow spanable)
func getIntSpan(_ spanable: some IntSpanable) -> IntSpan {
  spanable.getIntSpan()
}

// 'Holder' is not AddressableForDependencies.
// 'span' depends on the value of the borrowed argument.
//
// CHECK-LABEL: sil {{.*}}@$s4test13getHolderSpanys0D0VySiGAA0C0VF : $@convention(thin) (@guaranteed Holder) -> @lifetime(borrow 0) @owned Span<Int> {
// CHECK: bb0(%0 : @noImplicitCopy @guaranteed $Holder):
// CHECK: [[C:%.*]] = apply %{{.*}}<Holder>(%{{.*}}) : $@convention(thin) <τ_0_0 where τ_0_0 : IntSpanable>
// CHECK-SAME: (@in_guaranteed τ_0_0) -> @lifetime(borrow address_for_deps 0) @owned Span<Int>
// CHECK: mark_dependence [unresolved] [[C]] on %0
// CHECK-LABEL: } // end sil function '$s4test13getHolderSpanys0D0VySiGAA0C0VF'
@available(Span 0.1, *)
public func getHolderSpan(_ holder: borrowing Holder) -> IntSpan {
  let span = getIntSpan(holder)
  return span
}

// CHECK-LABEL: sil {{.*}}@$s4test0A10HolderSpanSiyF : $@convention(thin) () -> Int {
// CHECK: [[C1:%.*]] = apply %{{.*}}(%{{.*}}) : $@convention(method) (@owned C, @thin Holder.Type) -> @owned Holder
// CHECK: [[MV:%.*]] = move_value [lexical] [var_decl] [[C1]]
// CHECK: [[C2:%.*]] = apply %{{.*}}([[MV]]) : $@convention(thin) (@guaranteed Holder) -> @lifetime(borrow 0) @owned Span<Int>
// CHECK: [[MD:%.*]] = mark_dependence [unresolved] [[C2]] on %10
// CHECK-LABEL: } // end sil function '$s4test0A10HolderSpanSiyF'
@available(Span 0.1, *)
public func testHolderSpan() -> Int {
  let c = C()
  let holder = Holder(consume c)
  let span = getHolderSpan(holder)
  return span[0]
}

// 'InlineHolder' is AddressableForDependencies.
// 'span' depends on the address of the borrowed argument.
//
// CHECK-LABEL: sil {{.*}}@$s4test19getInlineHolderSpanys0E0VySiGAA0cD0VF : $@convention(thin)
// CHECK-SAME: (@in_guaranteed InlineHolder) -> @lifetime(borrow address_for_deps 0) @owned Span<Int> {
// CHECK: [[VAR:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign]
// CHECK: [[A:%.*]] = moveonlywrapper_to_copyable_addr [[VAR]]
// CHECK: [[C:%.*]] = apply %{{.*}}<InlineHolder>([[A]]) : $@convention(thin) <τ_0_0 where τ_0_0 : IntSpanable>
// CHECK-SAME: (@in_guaranteed τ_0_0) -> @lifetime(borrow address_for_deps 0) @owned Span<Int>
// CHECK: [[MD:%.*]] = mark_dependence [unresolved] [[C]] on [[A]]
// CHECK-LABEL: } // end sil function '$s4test19getInlineHolderSpanys0E0VySiGAA0cD0VF'
@available(Span 0.1, *)
public func getInlineHolderSpan(_ holder: borrowing InlineHolder) -> IntSpan {
  let span = getIntSpan(holder)
  return span
}

// CHECK-LABEL: sil {{.*}}@$s4test0A16InlineHolderSpanSiyF : $@convention(thin) () -> Int {
// CHECK: [[STK:%.*]] = alloc_stack $InlineHolder
// CHECK: [[SB:%.*]] = store_borrow %{{.*}} to [[STK]]
// CHECK: [[C:%.*]] = apply %{{.*}}([[SB]]) : $@convention(thin)
// CHECK-SAME: (@in_guaranteed InlineHolder) -> @lifetime(borrow address_for_deps 0) @owned Span<Int>
// CHECK: [[MD:%.*]] = mark_dependence [unresolved] [[C]] on [[SB]]
// CHECK: [[MV:%.*]] = move_value [var_decl] [[MD]]
// CHECK: destroy_value [[MV]]
// CHECK: end_borrow [[SB]]
// CHECK: dealloc_stack [[STK]]
// CHECK-LABEL: } // end sil function '$s4test0A16InlineHolderSpanSiyF'
@available(Span 0.1, *)
public func testInlineHolderSpan() -> Int {
  let c = C()
  let holder = InlineHolder(consume c)
  let span = getInlineHolderSpan(holder)
  return span[0]
}
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -emit-sil -Xllvm -sil-print-after=lifetime-dependence-insertion -enable-builtin-module -sil-verify-all -module-name test -define-availability "Span 0.1:macOS 9999, iOS 9999, watchOS 9999, tvOS 9999, visionOS 9999" -enable-experimental-feature Lifetimes -enable-experimental-feature AddressableParameters -enable-experimental-feature AddressableTypes -o /dev/null > /dev/null
