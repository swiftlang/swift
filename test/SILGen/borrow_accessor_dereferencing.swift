// RUN: %target-swift-emit-silgen -module-name main -target %target-swift-6.2-abi-triple -enable-experimental-feature BuiltinModule -enable-experimental-feature Lifetimes -D ERRORS -verify %s -o /dev/null
// RUN: %target-swift-emit-silgen -module-name main -target %target-swift-6.2-abi-triple -enable-experimental-feature BuiltinModule -enable-experimental-feature Lifetimes %s | %FileCheck %s

// REQUIRES: swift_feature_BuiltinModule
// REQUIRES: swift_feature_Lifetimes

// A borrow accessor marked '@_dereferencing' must return the referent of a 'Builtin.Borrow' or an unsafe
// pointer, never memory inside 'self'.

import Builtin

struct BuiltinRef<Value: ~Copyable>: ~Escapable {
  let builtin: Builtin.Borrow<Value>

  @_lifetime(borrow value)
  init(_ value: borrowing Value) {
    builtin = Builtin.makeBorrow(value)
  }

  // CHECK-LABEL: sil hidden [dereferencing] [ossa] @$s4main10BuiltinRefVAARi_zrlE5valuexvb :
  // CHECK: dereference_borrow_addr
  // CHECK-LABEL: } // end sil function '$s4main10BuiltinRefVAARi_zrlE5valuexvb'
  var value: Value {
    @_dereferencing
    borrow { Builtin.dereferenceBorrow(builtin) }
  }
}

struct Pair {
  var first: Int
  var second: Int

  var sum: Int { first + second }
}

#if ERRORS
// A subscript that an extension adds to an unsafe pointer is not a dereference.
extension UnsafePointer {
  subscript(fakeValue i: Int) -> Pointee { get { unsafe pointee } }
  subscript(fakeString i: Int) -> String { get { "" } }
}

struct FakeDereferenceRef<T>: ~Escapable {
  let pointer: UnsafePointer<T>
  let intPointer: UnsafePointer<Int>

  @_lifetime(borrow owner)
  init(unsafeAddress pointer: UnsafePointer<T>, intPointer: UnsafePointer<Int>, borrowing owner: borrowing T) {
    unsafe self.pointer = pointer
    unsafe self.intPointer = intPointer
  }

  var value: T {
    @_dereferencing
    borrow { unsafe pointer[fakeValue: 0] } // expected-error {{invalid return value from a borrow accessor with '@_dereferencing'}}
    // expected-note @-1 {{the result must be dereferenced from a 'Builtin.Borrow' or an unsafe pointer}}
  }

  var string: String {
    @_dereferencing
    borrow { unsafe intPointer[fakeString: 0] } // expected-error {{invalid return value from a borrow accessor with '@_dereferencing'}}
    // expected-note @-1 {{the result must be dereferenced from a 'Builtin.Borrow' or an unsafe pointer}}
  }
}
#endif

struct PointerRef: ~Escapable {
  let pointer: UnsafePointer<Pair>
  let stored: Int

  @_lifetime(borrow owner)
  init(unsafeAddress pointer: UnsafePointer<Pair>, borrowing owner: borrowing Pair) {
    unsafe self.pointer = pointer
    self.stored = 0
  }

  // CHECK-LABEL: sil hidden [dereferencing] [ossa] @$s4main10PointerRefV7pointeeAA4PairVvb :
  var pointee: Pair {
    @_dereferencing
    borrow { unsafe pointer.pointee }
  }

  // A projection of the referent.
  //
  // CHECK-LABEL: sil hidden [dereferencing] [ossa] @$s4main10PointerRefV5firstSivb :
  var first: Int {
    @_dereferencing
    borrow { unsafe pointer.pointee.first }
  }

  // CHECK-LABEL: sil hidden [dereferencing] [ossa] @$s4main10PointerRefV7elementAA4PairVvb :
  var element: Pair {
    @_dereferencing
    borrow { unsafe pointer[1] }
  }

#if ERRORS
  // A getter is not a projection of the referent.
  var pointeeSum: Int {
    @_dereferencing
    borrow { unsafe pointer.pointee.sum } // expected-error {{invalid return value from a borrow accessor with '@_dereferencing'}}
    // expected-note @-1 {{the result must be dereferenced from a 'Builtin.Borrow' or an unsafe pointer, or returned by another '@_dereferencing' accessor}}
  }

  var storedValue: Int {
    @_dereferencing
    borrow { stored } // expected-error {{invalid return value from a borrow accessor with '@_dereferencing'}}
    // expected-note @-1 {{the result must be dereferenced from a 'Builtin.Borrow' or an unsafe pointer, or returned by another '@_dereferencing' accessor}}
  }

  // The pointer itself is stored in 'self'.
  var pointerValue: UnsafePointer<Pair> {
    @_dereferencing
    borrow { pointer } // expected-error {{invalid return value from a borrow accessor with '@_dereferencing'}}
    // expected-note @-1 {{the result must be dereferenced from a 'Builtin.Borrow' or an unsafe pointer, or returned by another '@_dereferencing' accessor}}
  }
#endif
}

// Forwarding to another '@_dereferencing' accessor returns the same referent.
extension PointerRef {
  // CHECK-LABEL: sil hidden [dereferencing] [ossa] @$s4main10PointerRefV15forwardedSecondSivb :
  var forwardedSecond: Int {
    @_dereferencing
    borrow { element.second }
  }

#if ERRORS
  var selfDependentPair: Pair {
    @_unsafeSelfDependentResult
    borrow { unsafe pointer.pointee }
  }

  // 'selfDependentPair' does not promise to return a referent.
  var forwardedSelfDependent: Int {
    @_dereferencing
    borrow { selfDependentPair.first } // expected-error {{invalid return value from a borrow accessor with '@_dereferencing'}}
    // expected-note @-1 {{the result must be dereferenced from a 'Builtin.Borrow' or an unsafe pointer, or returned by another '@_dereferencing' accessor}}
  }
#endif
}

// MARK: - Callers

// When the referent is the source of a scoped dependence, a caller borrows it in place instead of copying it, because a
// value that depends on a copy cannot inherit the accessor's lifetime dependence. Otherwise, the referent is copied.

struct Box {
  var items: [Int]
  var count: Int

  @_lifetime(borrow self)
  func itemsSpan() -> Span<Int> { items.span }

  consuming func consume() -> [Int] { items }
}

@_lifetime(borrow items)
func spanOfBorrowing(_ items: borrowing [Int]) -> Span<Int> { items.span }

@_lifetime(borrow items)
func spanOfDefault(_ items: [Int]) -> Span<Int> { items.span }

func takeConsuming(_ items: consuming [Int]) {}

func takeGeneric<T>(_ value: borrowing T) {}

func takeBorrowing(_ items: borrowing [Int]) {}

@_lifetime(borrow value)
func spanOfGeneric<T>(_ value: borrowing T) -> Span<Int> { fatalError() }

// CHECK-LABEL: sil hidden [ossa] @$s4main10getterBaseys4SpanVySiGAA10BuiltinRefVySaySiGGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Array<Int>>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[VALUE:%.*]] = load_borrow [[ADDR]]
// CHECK: apply %{{.*}}<Int>([[VALUE]]) : $@convention(method) <τ_0_0> (@guaranteed Array<τ_0_0>) -> @lifetime(borrow 0) @owned Span<τ_0_0>
// CHECK: end_borrow [[VALUE]]
// CHECK-LABEL: } // end sil function '$s4main10getterBaseys4SpanVySiGAA10BuiltinRefVySaySiGGF'
@_lifetime(copy ref)
func getterBase(_ ref: BuiltinRef<[Int]>) -> Span<Int> {
  ref.value.span
}

// CHECK-LABEL: sil hidden [ossa] @$s4main19projectedGetterBaseys4SpanVySiGAA10BuiltinRefVyAA3BoxVGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Box>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[ITEMS:%.*]] = struct_element_addr [[ADDR]], #Box.items
// CHECK: [[VALUE:%.*]] = load_borrow [[ITEMS]]
// CHECK: apply %{{.*}}<Int>([[VALUE]]) : $@convention(method) <τ_0_0> (@guaranteed Array<τ_0_0>) -> @lifetime(borrow 0) @owned Span<τ_0_0>
// CHECK-LABEL: } // end sil function '$s4main19projectedGetterBaseys4SpanVySiGAA10BuiltinRefVyAA3BoxVGF'
@_lifetime(copy ref)
func projectedGetterBase(_ ref: BuiltinRef<Box>) -> Span<Int> {
  ref.value.items.span
}

// Nothing depends on the element, so the referent is copied.
//
// CHECK-LABEL: sil hidden [ossa] @$s4main13subscriptBaseySiAA10BuiltinRefVySaySiGGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Array<Int>>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[COPY:%.*]] = load [copy] [[ADDR]]
// CHECK: [[BORROW:%.*]] = begin_borrow [[COPY]]
// CHECK: apply %{{.*}}<Int>(%{{.*}}, %{{.*}}, [[BORROW]]) : $@convention(method) <τ_0_0> (Int, @guaranteed Array<τ_0_0>) -> @out τ_0_0
// CHECK-LABEL: } // end sil function '$s4main13subscriptBaseySiAA10BuiltinRefVySaySiGGF'
func subscriptBase(_ ref: BuiltinRef<[Int]>) -> Int {
  ref.value[0]
}

// CHECK-LABEL: sil hidden [ossa] @$s4main10methodSelfys4SpanVySiGAA10BuiltinRefVyAA3BoxVGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Box>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[VALUE:%.*]] = load_borrow [[ADDR]]
// CHECK: apply %{{.*}}([[VALUE]]) : $@convention(method) (@guaranteed Box) -> @lifetime(borrow 0) @owned Span<Int>
// CHECK-LABEL: } // end sil function '$s4main10methodSelfys4SpanVySiGAA10BuiltinRefVyAA3BoxVGF'
@_lifetime(copy ref)
func methodSelf(_ ref: BuiltinRef<Box>) -> Span<Int> {
  ref.value.itemsSpan()
}

// CHECK-LABEL: sil hidden [ossa] @$s4main19consumingMethodSelfySaySiGAA10BuiltinRefVyAA3BoxVGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Box>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[COPY:%.*]] = load [copy] [[ADDR]]
// CHECK: apply %{{.*}}([[COPY]]) : $@convention(method) (@owned Box) -> @owned Array<Int>
// CHECK-LABEL: } // end sil function '$s4main19consumingMethodSelfySaySiGAA10BuiltinRefVyAA3BoxVGF'
func consumingMethodSelf(_ ref: BuiltinRef<Box>) -> [Int] {
  ref.value.consume()
}

// CHECK-LABEL: sil hidden [ossa] @$s4main17borrowingArgumentys4SpanVySiGAA10BuiltinRefVySaySiGGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Array<Int>>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[VALUE:%.*]] = load_borrow [[ADDR]]
// CHECK: apply %{{.*}}([[VALUE]]) : $@convention(thin) (@guaranteed Array<Int>) -> @lifetime(borrow 0) @owned Span<Int>
// CHECK-LABEL: } // end sil function '$s4main17borrowingArgumentys4SpanVySiGAA10BuiltinRefVySaySiGGF'
@_lifetime(copy ref)
func borrowingArgument(_ ref: BuiltinRef<[Int]>) -> Span<Int> {
  spanOfBorrowing(ref.value)
}

// CHECK-LABEL: sil hidden [ossa] @$s4main15defaultArgumentys4SpanVySiGAA10BuiltinRefVySaySiGGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Array<Int>>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[VALUE:%.*]] = load_borrow [[ADDR]]
// CHECK: apply %{{.*}}([[VALUE]]) : $@convention(thin) (@guaranteed Array<Int>) -> @lifetime(borrow 0) @owned Span<Int>
// CHECK-LABEL: } // end sil function '$s4main15defaultArgumentys4SpanVySiGAA10BuiltinRefVySaySiGGF'
@_lifetime(copy ref)
func defaultArgument(_ ref: BuiltinRef<[Int]>) -> Span<Int> {
  spanOfDefault(ref.value)
}

// CHECK-LABEL: sil hidden [ossa] @$s4main17consumingArgumentyyAA10BuiltinRefVySaySiGGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Array<Int>>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[COPY:%.*]] = load [copy] [[ADDR]]
// CHECK: apply %{{.*}}([[COPY]]) : $@convention(thin) (@owned Array<Int>) -> ()
// CHECK-LABEL: } // end sil function '$s4main17consumingArgumentyyAA10BuiltinRefVySaySiGGF'
func consumingArgument(_ ref: BuiltinRef<[Int]>) {
  takeConsuming(ref.value)
}

// CHECK-LABEL: sil hidden [ossa] @$s4main16dependentGenericys4SpanVySiGAA10BuiltinRefVySaySiGGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Array<Int>>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: apply %{{.*}}<Array<Int>>([[ADDR]]) : $@convention(thin) <τ_0_0> (@in_guaranteed τ_0_0) -> @lifetime(borrow address_for_deps 0) @owned Span<Int>
// CHECK-LABEL: } // end sil function '$s4main16dependentGenericys4SpanVySiGAA10BuiltinRefVySaySiGGF'
@_lifetime(copy ref)
func dependentGeneric(_ ref: BuiltinRef<[Int]>) -> Span<Int> {
  spanOfGeneric(ref.value)
}

// Nothing depends on the argument, so the referent is copied.
//
// CHECK-LABEL: sil hidden [ossa] @$s4main15genericArgumentyyAA10BuiltinRefVySaySiGGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Array<Int>>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[COPY:%.*]] = load [copy] [[ADDR]]
// CHECK: [[TEMP:%.*]] = alloc_stack $Array<Int>
// CHECK: store [[COPY]] to [init] [[TEMP]]
// CHECK: apply %{{.*}}<Array<Int>>([[TEMP]]) : $@convention(thin) <τ_0_0> (@in_guaranteed τ_0_0) -> ()
// CHECK-LABEL: } // end sil function '$s4main15genericArgumentyyAA10BuiltinRefVySaySiGGF'
func genericArgument(_ ref: BuiltinRef<[Int]>) {
  takeGeneric(ref.value)
}

// CHECK-LABEL: sil hidden [ossa] @$s4main20nonDependentArgumentyyAA10BuiltinRefVySaySiGGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Array<Int>>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[COPY:%.*]] = load [copy] [[ADDR]]
// CHECK: apply %{{.*}}([[COPY]]) : $@convention(thin) (@guaranteed Array<Int>) -> ()
// CHECK-LABEL: } // end sil function '$s4main20nonDependentArgumentyyAA10BuiltinRefVySaySiGGF'
func nonDependentArgument(_ ref: BuiltinRef<[Int]>) {
  takeBorrowing(ref.value)
}

// CHECK-LABEL: sil hidden [ossa] @$s4main9copyToLetySiAA10BuiltinRefVySaySiGGF :
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Array<Int>>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[COPY:%.*]] = load [copy] [[ADDR]]
// CHECK: move_value [var_decl] [[COPY]]
// CHECK-LABEL: } // end sil function '$s4main9copyToLetySiAA10BuiltinRefVySaySiGGF'
func copyToLet(_ ref: BuiltinRef<[Int]>) -> Int {
  let copy = ref.value
  return copy.count
}

// Only the referent is borrowed in place. The access to the variable holding the BuiltinRef ends after copying it.
// CHECK-LABEL: sil hidden [ossa] @$s4main7varBaseys4SpanVySiGAA10BuiltinRefVySaySiGGF :
// CHECK: [[ACCESS:%.*]] = begin_access [read] [unknown]
// CHECK: [[REF:%.*]] = load [copy] [[ACCESS]]
// CHECK: end_access [[ACCESS]]
// CHECK: [[ADDR:%.*]] = apply %{{.*}}<Array<Int>>(%{{.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed BuiltinRef<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: [[VALUE:%.*]] = load_borrow [[ADDR]]
// CHECK: apply %{{.*}}<Int>([[VALUE]]) : $@convention(method) <τ_0_0> (@guaranteed Array<τ_0_0>) -> @lifetime(borrow 0) @owned Span<τ_0_0>
// CHECK-LABEL: } // end sil function '$s4main7varBaseys4SpanVySiGAA10BuiltinRefVySaySiGGF'
@_lifetime(copy ref)
func varBase(_ ref: BuiltinRef<[Int]>) -> Span<Int> {
  var local = ref
  local = ref
  return local.value.span
}
