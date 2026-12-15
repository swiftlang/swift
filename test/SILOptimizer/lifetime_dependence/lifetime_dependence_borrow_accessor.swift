// RUN: %target-swift-frontend %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -sil-verify-all \
// RUN:   -module-name test \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -disable-availability-checking \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -enable-experimental-feature BorrowAndMutateAccessors \
// RUN:   -enable-experimental-feature AddressableParameters \
// RUN:   -enable-experimental-feature AddressableTypes

// Check which value each dependence is rooted at.
//
// RUN: %target-swift-frontend %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -module-name test \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -disable-availability-checking \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -enable-experimental-feature BorrowAndMutateAccessors \
// RUN:   -enable-experimental-feature AddressableParameters \
// RUN:   -enable-experimental-feature AddressableTypes \
// RUN:   -Xllvm -sil-print-after=lifetime-dependence-insertion 2>&1 | %FileCheck %s

// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_feature_BorrowAndMutateAccessors
// REQUIRES: swift_feature_AddressableParameters
// REQUIRES: swift_feature_AddressableTypes

struct Wrapped {
  var span: Span<Int> {
    @_lifetime(borrow self)
    get { fatalError() }
  }
}

final class Holder {
  let _wrapped: Wrapped

  init(wrapped: Wrapped) { self._wrapped = wrapped }

  var wrapped: Wrapped {
    borrow { return _wrapped }
  }
}

// `Wrapped` above is empty, so the accessor's result is trivial and has no
// borrow introducers at all. A non-trivial result takes a different path -- the
// introducer walk reaches the accessor's `self` argument on its own -- so both
// have to be covered.
final class RichHolder {
  let _data = [1, 2, 3]

  var data: [Int] {
    borrow { return _data }
  }
}

// MARK: - Accepted

// The base is a guaranteed argument, so the accessor's result is valid for the
// whole function and the dependence roots at the argument.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test12fromArgumentys4SpanVySiGAA6HolderCF : $@convention(thin) (@guaranteed Holder) -> @lifetime(borrow 0) @owned Span<Int> {
// CHECK: bb0(%0 : @guaranteed $Holder):
// CHECK: [[WRAPPED:%.*]] = apply %{{.*}}(%0) : $@convention(method) (@guaranteed Holder) -> @guaranteed Wrapped
// CHECK: [[SPAN:%.*]] = apply %{{.*}}([[WRAPPED]]) : $@convention(method) (Wrapped) -> @lifetime(borrow 0) @owned Span<Int>
// CHECK: mark_dependence [unresolved] [[SPAN]] on %0
// CHECK-LABEL: } // end sil function '$s4test12fromArgumentys4SpanVySiGAA6HolderCF'
@_lifetime(borrow h)
func fromArgument(_ h: Holder) -> Span<Int> {
  return h.wrapped.span
}

// The reference reaches the accessor through a `struct_extract` of a borrowed
// struct. SILGen copies and borrows that reference just for the accessor call,
// so the dependence must root at the borrowed struct instead.
struct Outer {
  let holder: Holder

  // CHECK-LABEL: sil hidden [ossa] @$s4test5OuterV4spans4SpanVySiGvg : $@convention(method) (@guaranteed Outer) -> @lifetime(borrow 0) @owned Span<Int> {
  // CHECK: bb0(%0 : @guaranteed $Outer):
  // CHECK: struct_extract %0, #Outer.holder
  // CHECK: [[SPAN:%.*]] = apply %{{.*}} : $@convention(method) (Wrapped) -> @lifetime(borrow 0) @owned Span<Int>
  // CHECK: mark_dependence [unresolved] [[SPAN]] on %0
  // CHECK-LABEL: } // end sil function '$s4test5OuterV4spans4SpanVySiGvg'
  var span: Span<Int> {
    @_lifetime(borrow self)
    get {
      holder.wrapped.span
    }
  }
}

// A dependent value used within the function, rather than returned.
func localUse(_ h: Holder) -> Int {
  let span = h.wrapped.span
  return span.count
}

// The same two shapes with a non-trivial accessor result. These reach the
// accessor's `self` argument through the borrow introducer walk rather than
// through the trivial path, so they must root at the same place.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test8richFromys4SpanVySiGAA10RichHolderCF : $@convention(thin) (@guaranteed RichHolder) -> @lifetime(borrow 0) @owned Span<Int> {
// CHECK: bb0(%0 : @guaranteed $RichHolder):
// CHECK: mark_dependence [unresolved] %{{.*}} on %0
// CHECK-LABEL: } // end sil function '$s4test8richFromys4SpanVySiGAA10RichHolderCF'
@_lifetime(borrow h)
func richFrom(_ h: RichHolder) -> Span<Int> {
  return h.data.span
}

struct RichOuter {
  let holder: RichHolder

  // CHECK-LABEL: sil hidden [ossa] @$s4test9RichOuterV4spans4SpanVySiGvg : $@convention(method) (@guaranteed RichOuter) -> @lifetime(borrow 0) @owned Span<Int> {
  // CHECK: bb0(%0 : @guaranteed $RichOuter):
  // CHECK: struct_extract %0, #RichOuter.holder
  // CHECK: mark_dependence [unresolved] %{{.*}} on %0
  // CHECK-LABEL: } // end sil function '$s4test9RichOuterV4spans4SpanVySiGvg'
  var span: Span<Int> {
    @_lifetime(borrow self)
    get {
      holder.data.span
    }
  }
}

// rdar://191315943: SILGen borrows a noncopyable 'self' just for the borrow accessor call and copies the copyable
// element into a temporary, so the dependence must root at 'self' rather than at that temporary borrow.
struct TrivialElement {}

struct ElementWrapper: ~Copyable {
  let items: UniqueArray<TrivialElement>

  // CHECK-LABEL: sil hidden [ossa] @$s4test14ElementWrapperV5firsts3RefVyAA07TrivialB0VGvg : $@convention(method) (@guaranteed ElementWrapper) -> @lifetime(borrow 0) @owned Ref<TrivialElement> {
  // CHECK: bb0(%0 : @guaranteed $ElementWrapper):
  // CHECK: mark_dependence_addr [unresolved] %{{.*}} on %0
  // CHECK-LABEL: } // end sil function '$s4test14ElementWrapperV5firsts3RefVyAA07TrivialB0VGvg'
  var first: Ref<TrivialElement> {
    Ref(items[0])
  }
}

// MARK: - Accessor conventions

// Each combination of the accessor's 'self' convention and result convention must root the dependence at the
// accessor's base. A base that is a stored property of a noncopyable struct is copied and borrowed just for the
// accessor call, and a loadable base of an @in_guaranteed accessor is stored to a temporary.

// @guaranteed self, @guaranteed result

struct GuaranteedBox {
  var _array: [Int]
  var array: [Int] {
    borrow { return _array }
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s4test30guaranteedSelfGuaranteedResultys4SpanVySiGAA0D3BoxVF : $@convention(thin) (@guaranteed GuaranteedBox) -> @lifetime(borrow 0) @owned Span<Int> {
// CHECK: bb0(%0 : @guaranteed $GuaranteedBox):
// CHECK: apply %{{.*}} : $@convention(method) (@guaranteed GuaranteedBox) -> @guaranteed Array<Int>
// CHECK: mark_dependence [unresolved] %{{.*}} on %0
// CHECK-LABEL: } // end sil function '$s4test30guaranteedSelfGuaranteedResultys4SpanVySiGAA0D3BoxVF'
@_lifetime(borrow b)
func guaranteedSelfGuaranteedResult(_ b: GuaranteedBox) -> Span<Int> {
  return b.array.span
}

// CHECK-LABEL: sil hidden [ossa] @$s4test33guaranteedSelfGuaranteedResultRefys0F0VySaySiGGAA0D3BoxVF : $@convention(thin) (@guaranteed GuaranteedBox) -> @lifetime(borrow 0) @owned Ref<Array<Int>> {
// CHECK: bb0(%0 : @guaranteed $GuaranteedBox):
// CHECK: apply %{{.*}} : $@convention(method) (@guaranteed GuaranteedBox) -> @guaranteed Array<Int>
// CHECK: mark_dependence_addr [unresolved] %{{.*}} on %0
// CHECK-LABEL: } // end sil function '$s4test33guaranteedSelfGuaranteedResultRefys0F0VySaySiGGAA0D3BoxVF'
@_lifetime(borrow b)
func guaranteedSelfGuaranteedResultRef(_ b: GuaranteedBox) -> Ref<[Int]> {
  return Ref(b.array)
}

// @in_guaranteed self, @guaranteed result

struct AddressOnlyBox {
  var _array: [Int]
  var _extra: Any
  var array: [Int] {
    borrow { return _array }
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s4test016inGuaranteedSelfC6Resultys4SpanVySiGAA14AddressOnlyBoxVF : $@convention(thin) (@in_guaranteed AddressOnlyBox) -> @lifetime(borrow 0) @owned Span<Int> {
// CHECK: bb0(%0 : $*AddressOnlyBox):
// CHECK: apply %{{.*}} : $@convention(method) (@in_guaranteed AddressOnlyBox) -> @guaranteed Array<Int>
// CHECK: mark_dependence [unresolved] %{{.*}} on %0
// CHECK-LABEL: } // end sil function '$s4test016inGuaranteedSelfC6Resultys4SpanVySiGAA14AddressOnlyBoxVF'
@_lifetime(borrow b)
func inGuaranteedSelfGuaranteedResult(_ b: AddressOnlyBox) -> Span<Int> {
  return b.array.span
}

struct GenericArrayBox<T> {
  var _array: [Int]
  var _t: T
  var array: [Int] {
    borrow { return _array }
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s4test016inGuaranteedSelfC15ResultTemporaryys4SpanVySiGAA15GenericArrayBoxVyyXlGF : $@convention(thin) (@guaranteed GenericArrayBox<AnyObject>) -> @lifetime(borrow 0) @owned Span<Int> {
// CHECK: bb0(%0 : @guaranteed $GenericArrayBox<AnyObject>):
// CHECK: apply %{{.*}} : $@convention(method) <τ_0_0> (@in_guaranteed GenericArrayBox<τ_0_0>) -> @guaranteed Array<Int>
// CHECK: mark_dependence [unresolved] %{{.*}} on %0
// CHECK-LABEL: } // end sil function '$s4test016inGuaranteedSelfC15ResultTemporaryys4SpanVySiGAA15GenericArrayBoxVyyXlGF'
@_lifetime(borrow b)
func inGuaranteedSelfGuaranteedResultTemporary(_ b: GenericArrayBox<AnyObject>) -> Span<Int> {
  return b.array.span
}

// CHECK-LABEL: sil hidden [ossa] @$s4test016inGuaranteedSelfC18ResultTemporaryRefys0G0VySaySiGGAA15GenericArrayBoxVyyXlGF : $@convention(thin) (@guaranteed GenericArrayBox<AnyObject>) -> @lifetime(borrow 0) @owned Ref<Array<Int>> {
// CHECK: bb0(%0 : @guaranteed $GenericArrayBox<AnyObject>):
// CHECK: apply %{{.*}} : $@convention(method) <τ_0_0> (@in_guaranteed GenericArrayBox<τ_0_0>) -> @guaranteed Array<Int>
// CHECK: mark_dependence_addr [unresolved] %{{.*}} on %0
// CHECK-LABEL: } // end sil function '$s4test016inGuaranteedSelfC18ResultTemporaryRefys0G0VySaySiGGAA15GenericArrayBoxVyyXlGF'
@_lifetime(borrow b)
func inGuaranteedSelfGuaranteedResultTemporaryRef(_ b: GenericArrayBox<AnyObject>) -> Ref<[Int]> {
  return Ref(b.array)
}

struct GenericArrayBoxWrapper: ~Copyable {
  let box: GenericArrayBox<AnyObject>

  // CHECK-LABEL: sil hidden [ossa] @$s4test22GenericArrayBoxWrapperV4spans4SpanVySiGvg : $@convention(method) (@guaranteed GenericArrayBoxWrapper) -> @lifetime(borrow 0) @owned Span<Int> {
  // CHECK: bb0(%0 : @guaranteed $GenericArrayBoxWrapper):
  // CHECK: apply %{{.*}} : $@convention(method) <τ_0_0> (@in_guaranteed GenericArrayBox<τ_0_0>) -> @guaranteed Array<Int>
  // CHECK: mark_dependence [unresolved] %{{.*}} on %0
  // CHECK-LABEL: } // end sil function '$s4test22GenericArrayBoxWrapperV4spans4SpanVySiGvg'
  var span: Span<Int> {
    @_lifetime(borrow self)
    get { box.array.span }
  }

  // CHECK-LABEL: sil hidden [ossa] @$s4test22GenericArrayBoxWrapperV3refs3RefVySaySiGGvg : $@convention(method) (@guaranteed GenericArrayBoxWrapper) -> @lifetime(borrow 0) @owned Ref<Array<Int>> {
  // CHECK: bb0(%0 : @guaranteed $GenericArrayBoxWrapper):
  // CHECK: apply %{{.*}} : $@convention(method) <τ_0_0> (@in_guaranteed GenericArrayBox<τ_0_0>) -> @guaranteed Array<Int>
  // CHECK: mark_dependence_addr [unresolved] %{{.*}} on %0
  // CHECK-LABEL: } // end sil function '$s4test22GenericArrayBoxWrapperV3refs3RefVySaySiGGvg'
  var ref: Ref<[Int]> {
    @_lifetime(borrow self)
    get { Ref(box.array) }
  }
}

// @guaranteed self, @guaranteed_address result

final class ClassBox<T> {
  let _value: T
  init(_ value: T) { _value = value }
  var value: T {
    borrow { return _value }
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s4test37guaranteedSelfGuaranteedAddressResultys4SpanVySiGAA8ClassBoxCySaySiGGF : $@convention(thin) (@guaranteed ClassBox<Array<Int>>) -> @lifetime(borrow 0) @owned Span<Int> {
// CHECK: bb0(%0 : @guaranteed $ClassBox<Array<Int>>):
// CHECK: apply %{{.*}} : $@convention(method) <τ_0_0> (@guaranteed ClassBox<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: mark_dependence [unresolved] %{{.*}} on %0
// CHECK-LABEL: } // end sil function '$s4test37guaranteedSelfGuaranteedAddressResultys4SpanVySiGAA8ClassBoxCySaySiGGF'
@_lifetime(borrow b)
func guaranteedSelfGuaranteedAddressResult(_ b: ClassBox<[Int]>) -> Span<Int> {
  return b.value.span
}

struct ClassBoxWrapper: ~Copyable {
  let box: ClassBox<[Int]>

  // CHECK-LABEL: sil hidden [ossa] @$s4test15ClassBoxWrapperV4spans4SpanVySiGvg : $@convention(method) (@guaranteed ClassBoxWrapper) -> @lifetime(borrow 0) @owned Span<Int> {
  // CHECK: bb0(%0 : @guaranteed $ClassBoxWrapper):
  // CHECK: apply %{{.*}} : $@convention(method) <τ_0_0> (@guaranteed ClassBox<τ_0_0>) -> @guaranteed_address τ_0_0
  // CHECK: mark_dependence [unresolved] %{{.*}} on %0
  // CHECK-LABEL: } // end sil function '$s4test15ClassBoxWrapperV4spans4SpanVySiGvg'
  var span: Span<Int> {
    @_lifetime(borrow self)
    get { box.value.span }
  }

  // CHECK-LABEL: sil hidden [ossa] @$s4test15ClassBoxWrapperV3refs3RefVySaySiGGvg : $@convention(method) (@guaranteed ClassBoxWrapper) -> @lifetime(borrow 0) @owned Ref<Array<Int>> {
  // CHECK: bb0(%0 : @guaranteed $ClassBoxWrapper):
  // CHECK: apply %{{.*}} : $@convention(method) <τ_0_0> (@guaranteed ClassBox<τ_0_0>) -> @guaranteed_address τ_0_0
  // CHECK: mark_dependence_addr [unresolved] %{{.*}} on %0
  // CHECK-LABEL: } // end sil function '$s4test15ClassBoxWrapperV3refs3RefVySaySiGGvg'
  var ref: Ref<[Int]> {
    @_lifetime(borrow self)
    get { Ref(box.value) }
  }
}

// @in_guaranteed self, @guaranteed_address result

struct GenericBox<T> {
  var _value: T
  var value: T {
    borrow { return _value }
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s4test016inGuaranteedSelfC13AddressResultys4SpanVySiGAA10GenericBoxVySaySiGGF : $@convention(thin) (@guaranteed GenericBox<Array<Int>>) -> @lifetime(borrow 0) @owned Span<Int> {
// CHECK: bb0(%0 : @guaranteed $GenericBox<Array<Int>>):
// CHECK: apply %{{.*}} : $@convention(method) <τ_0_0> (@in_guaranteed GenericBox<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: mark_dependence [unresolved] %{{.*}} on %0
// CHECK-LABEL: } // end sil function '$s4test016inGuaranteedSelfC13AddressResultys4SpanVySiGAA10GenericBoxVySaySiGGF'
@_lifetime(borrow b)
func inGuaranteedSelfGuaranteedAddressResult(_ b: GenericBox<[Int]>) -> Span<Int> {
  return b.value.span
}

// CHECK-LABEL: sil hidden [ossa] @$s4test016inGuaranteedSelfC16AddressResultRefys0G0VySaySiGGAA10GenericBoxVyAEGF : $@convention(thin) (@guaranteed GenericBox<Array<Int>>) -> @lifetime(borrow 0) @owned Ref<Array<Int>> {
// CHECK: bb0(%0 : @guaranteed $GenericBox<Array<Int>>):
// CHECK: apply %{{.*}} : $@convention(method) <τ_0_0> (@in_guaranteed GenericBox<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK: mark_dependence_addr [unresolved] %{{.*}} on %0
// CHECK-LABEL: } // end sil function '$s4test016inGuaranteedSelfC16AddressResultRefys0G0VySaySiGGAA10GenericBoxVyAEGF'
@_lifetime(borrow b)
func inGuaranteedSelfGuaranteedAddressResultRef(_ b: GenericBox<[Int]>) -> Ref<[Int]> {
  return Ref(b.value)
}

struct GenericBoxWrapper: ~Copyable {
  let box: GenericBox<[Int]>

  // CHECK-LABEL: sil hidden [ossa] @$s4test17GenericBoxWrapperV4spans4SpanVySiGvg : $@convention(method) (@guaranteed GenericBoxWrapper) -> @lifetime(borrow 0) @owned Span<Int> {
  // CHECK: bb0(%0 : @guaranteed $GenericBoxWrapper):
  // CHECK: apply %{{.*}} : $@convention(method) <τ_0_0> (@in_guaranteed GenericBox<τ_0_0>) -> @guaranteed_address τ_0_0
  // CHECK: mark_dependence [unresolved] %{{.*}} on %0
  // CHECK-LABEL: } // end sil function '$s4test17GenericBoxWrapperV4spans4SpanVySiGvg'
  var span: Span<Int> {
    @_lifetime(borrow self)
    get { box.value.span }
  }
}

// @guaranteed self, @inout result

struct LoadablePointerBox {
  let _storage: UnsafeMutablePointer<[Int]>
  let _owner: AnyObject
  var array: [Int] {
    @_unsafeSelfDependentResult
    borrow { return _storage.pointee }
    @_unsafeSelfDependentResult
    nonmutating mutate { return &_storage.pointee }
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s4test25guaranteedSelfInoutResultys11MutableSpanVySiGAA18LoadablePointerBoxVF : $@convention(thin) (@guaranteed LoadablePointerBox) -> @lifetime(borrow 0) @owned MutableSpan<Int> {
// CHECK: bb0(%0 : @guaranteed $LoadablePointerBox):
// CHECK: apply %{{.*}} : $@convention(method) (@guaranteed LoadablePointerBox) -> @inout Array<Int>
// CHECK: mark_dependence [unresolved] %{{.*}} on %0
// CHECK-LABEL: } // end sil function '$s4test25guaranteedSelfInoutResultys11MutableSpanVySiGAA18LoadablePointerBoxVF'
@_lifetime(borrow b)
func guaranteedSelfInoutResult(_ b: LoadablePointerBox) -> MutableSpan<Int> {
  return b.array.mutableSpan
}

struct LoadablePointerBoxWrapper: ~Copyable {
  let box: LoadablePointerBox

  // CHECK-LABEL: sil hidden [ossa] @$s4test25LoadablePointerBoxWrapperV11mutableSpans07MutableG0VySiGvg : $@convention(method) (@guaranteed LoadablePointerBoxWrapper) -> @lifetime(borrow 0) @owned MutableSpan<Int> {
  // CHECK: bb0(%0 : @guaranteed $LoadablePointerBoxWrapper):
  // CHECK: apply %{{.*}} : $@convention(method) (@guaranteed LoadablePointerBox) -> @inout Array<Int>
  // CHECK: mark_dependence [unresolved] %{{.*}} on %0
  // CHECK-LABEL: } // end sil function '$s4test25LoadablePointerBoxWrapperV11mutableSpans07MutableG0VySiGvg'
  var mutableSpan: MutableSpan<Int> {
    @_lifetime(borrow self)
    get { box.array.mutableSpan }
  }

  // CHECK-LABEL: sil hidden [ossa] @$s4test25LoadablePointerBoxWrapperV10mutableRefs07MutableG0VySaySiGGvg : $@convention(method) (@guaranteed LoadablePointerBoxWrapper) -> @lifetime(borrow 0) @owned MutableRef<Array<Int>> {
  // CHECK: bb0(%0 : @guaranteed $LoadablePointerBoxWrapper):
  // CHECK: apply %{{.*}} : $@convention(method) (@guaranteed LoadablePointerBox) -> @inout Array<Int>
  // CHECK: mark_dependence [unresolved] %{{.*}} on %0
  // CHECK-LABEL: } // end sil function '$s4test25LoadablePointerBoxWrapperV10mutableRefs07MutableG0VySaySiGGvg'
  var mutableRef: MutableRef<[Int]> {
    @_lifetime(borrow self)
    get { MutableRef(&box.array) }
  }
}

// @in_guaranteed self, @inout result

struct PointerBox {
  let _storage: UnsafeMutablePointer<[Int]>
  var _extra: Any
  var array: [Int] {
    @_unsafeSelfDependentResult
    borrow { return _storage.pointee }
    @_unsafeSelfDependentResult
    nonmutating mutate { return &_storage.pointee }
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s4test27inGuaranteedSelfInoutResultys11MutableSpanVySiGAA10PointerBoxVF : $@convention(thin) (@in_guaranteed PointerBox) -> @lifetime(borrow 0) @owned MutableSpan<Int> {
// CHECK: bb0(%0 : $*PointerBox):
// CHECK: apply %{{.*}} : $@convention(method) (@in_guaranteed PointerBox) -> @inout Array<Int>
// CHECK: mark_dependence [unresolved] %{{.*}} on %0
// CHECK-LABEL: } // end sil function '$s4test27inGuaranteedSelfInoutResultys11MutableSpanVySiGAA10PointerBoxVF'
@_lifetime(borrow b)
func inGuaranteedSelfInoutResult(_ b: PointerBox) -> MutableSpan<Int> {
  return b.array.mutableSpan
}

struct PointerBoxWrapper: ~Copyable {
  let box: PointerBox

  // CHECK-LABEL: sil hidden [ossa] @$s4test17PointerBoxWrapperV10mutableRefs07MutableF0VySaySiGGvg : $@convention(method) (@in_guaranteed PointerBoxWrapper) -> @lifetime(borrow 0) @owned MutableRef<Array<Int>> {
  // CHECK: bb0(%0 : $*PointerBoxWrapper):
  // CHECK: apply %{{.*}} : $@convention(method) (@in_guaranteed PointerBox) -> @inout Array<Int>
  // CHECK: mark_dependence [unresolved] %{{.*}} on %0
  // CHECK-LABEL: } // end sil function '$s4test17PointerBoxWrapperV10mutableRefs07MutableF0VySaySiGGvg'
  var mutableRef: MutableRef<[Int]> {
    @_lifetime(borrow self)
    get { MutableRef(&box.array) }
  }
}

// The witness thunk returns the address result from a load_borrow of its
// @in_guaranteed ~Escapable self.

protocol ElementContainer: ~Copyable, ~Escapable {
  associatedtype Element: ~Copyable
  subscript(index: Int) -> Element { borrow }
}

struct ElementSpan<Element: ~Copyable>: ~Copyable, ~Escapable {
  let _start: UnsafeMutablePointer<Element>

  subscript(index: Int) -> Element {
    @_unsafeSelfDependentResult
    borrow { return unsafe _start[index] }
  }
}

extension ElementSpan: ElementContainer where Element: ~Copyable {}

// MARK: - @_dereferencing

// A value borrowed from the result of a @_dereferencing accessor inherits the dependence of the accessor's 'self'.

// SILGen borrows a noncopyable referent in place, so the span inherits the dependence of 'ref'.
struct NCItems: ~Copyable {
  var items: [Int]

  var span: Span<Int> {
    @_lifetime(borrow self)
    get { items.span }
  }

  @_lifetime(borrow self)
  func itemsSpan() -> Span<Int> { items.span }
}

struct PointerRef<T: ~Copyable>: ~Escapable {
  let pointer: UnsafePointer<T>

  @_lifetime(borrow owner)
  init(unsafeAddress pointer: UnsafePointer<T>, borrowing owner: borrowing T) {
    unsafe self.pointer = pointer
  }

  var value: T {
    @_dereferencing
    borrow { unsafe pointer.pointee }
  }
}

@_lifetime(copy ref)
func noncopyableReferent(_ ref: PointerRef<NCItems>) -> Span<Int> {
  ref.value.span
}

// SILGen borrows a noncopyable method 'self' with a load [copy], which the move-only checker rewrites to a borrow.
@_lifetime(copy ref)
func noncopyableReferentMethod(_ ref: PointerRef<NCItems>) -> Span<Int> {
  ref.value.itemsSpan()
}

struct ItemsAndCount {
  var items: [Int]
  var count: Int
}

// A loadable 'self' makes the accessor return a guaranteed object. SILGen projects 'items' from it in place rather than
// from a copy, so the span inherits the dependence of 'ref'.
struct ObjectRef: ~Escapable {
  let pointer: UnsafePointer<ItemsAndCount>

  @_lifetime(borrow owner)
  init(unsafeAddress pointer: UnsafePointer<ItemsAndCount>, borrowing owner: borrowing ItemsAndCount) {
    unsafe self.pointer = pointer
  }

  var value: ItemsAndCount {
    @_dereferencing
    borrow { unsafe pointer.pointee }
  }
}

@_lifetime(copy ref)
func objectRefValue(_ ref: ObjectRef) -> Span<Int> {
  ref.value.items.span
}

// MARK: - Ref.value

// rdar://195167236: Ref.value returns the referent, not memory inside the Ref. A value borrowed through it inherits the
// Ref's dependence rather than depending on the Ref itself.

// CHECK-LABEL: sil hidden [ossa] @$s4test16refArgumentValueys4SpanVySiGs3RefVySaySiGGF : $@convention(thin) (@guaranteed Ref<Array<Int>>) -> @lifetime(copy 0) @owned Span<Int> {
// CHECK: [[SPAN:%.*]] = apply %{{.*}} : $@convention(method) <τ_0_0> (@guaranteed Array<τ_0_0>) -> @lifetime(borrow 0) @owned Span<τ_0_0>
// CHECK-NOT: mark_dependence [unresolved] [[SPAN]]
// CHECK-LABEL: } // end sil function '$s4test16refArgumentValueys4SpanVySiGs3RefVySaySiGGF'
@_lifetime(copy ref)
func refArgumentValue(_ ref: Ref<[Int]>) -> Span<Int> {
  ref.value.span
}

// The Ref's own dependence on 'array' remains.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test13localRefValueys4SpanVySiGSaySiGF : $@convention(thin) (@guaranteed Array<Int>) -> @lifetime(borrow 0) @owned Span<Int> {
// CHECK: mark_dependence_addr [unresolved] %{{.*}} on %0
// CHECK: [[SPAN:%.*]] = apply %{{.*}} : $@convention(method) <τ_0_0> (@guaranteed Array<τ_0_0>) -> @lifetime(borrow 0) @owned Span<τ_0_0>
// CHECK-NOT: mark_dependence [unresolved] [[SPAN]]
// CHECK-LABEL: } // end sil function '$s4test13localRefValueys4SpanVySiGSaySiGF'
@_lifetime(borrow array)
func localRefValue(_ array: borrowing [Int]) -> Span<Int> {
  let ref = Ref(array)
  return ref.value.span
}

@_lifetime(borrow array)
func temporaryRefValue(_ array: borrowing [Int]) -> Span<Int> {
  Ref(array).value.span
}

@_lifetime(copy ref)
func noncopyableRefValue(_ ref: Ref<UniqueArray<Int>>) -> Span<Int> {
  ref.value.span
}

// A copy of the referent is independent of the Ref.
func copyOutOfRef(_ ref: Ref<[Int]>) -> [Int] {
  ref.value
}

func copyOutOfLocalRef() -> [Int] {
  let local = [1, 2, 3]
  return Ref(local).value
}

// The copy is used after the mutation, but the access to 'array' only covers the copy itself.
func copyOutOfScopedRef() -> [Int] {
  var array = [1, 2, 3]
  let copy: [Int]
  do {
    let ref = Ref(array)
    copy = ref.value
  }
  array.append(4)
  return copy
}

// SILGen borrows the referent in place, so an addressable dependence is on the referent's memory.

@_addressableForDependencies
struct InlineInt {
  var value: Int

  var span: Span<Int> {
    @_lifetime(borrow self)
    get { fatalError() }
  }
}

@_lifetime(copy ref)
func inlineRefValue(_ ref: Ref<InlineInt>) -> Span<Int> {
  ref.value.span
}

@_lifetime(borrow array)
func addressableSpan(_ array: borrowing @_addressable [Int]) -> Span<Int> { array.span }

@_lifetime(copy ref)
func addressableRefValue(_ ref: Ref<[Int]>) -> Span<Int> {
  addressableSpan(ref.value)
}

// A copy of the referent is independent of the Ref, so a value borrowed from the copy cannot outlive the copy.

@_lifetime(copy ref)
func copiedRefValue(_ ref: Ref<[Int]>) -> Span<Int> {
  let copy = ref.value // expected-note {{it depends on the lifetime of variable 'copy'}}
  return copy.span // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1{{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(copy ref)
func copiedInlineRefValue(_ ref: Ref<InlineInt>) -> Span<Int> {
  let copy = ref.value // expected-note {{it depends on the lifetime of variable 'copy'}}
  return copy.span // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1{{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(copy ref)
func addressableCopiedRefValue(_ ref: Ref<[Int]>) -> Span<Int> {
  let copy = ref.value // expected-note {{it depends on the lifetime of variable 'copy'}}
  return addressableSpan(copy) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1{{this use causes the lifetime-dependent value to escape}}
}

// The result of a borrow accessor on the referent is within the referent's borrow scope.

@_lifetime(copy ref)
func refValueBorrowAccessor(_ ref: Ref<GuaranteedBox>) -> Span<Int> {
  ref.value.array.span
}

@_lifetime(copy ref)
func refValueAddressBorrowAccessor(_ ref: Ref<GenericBox<[Int]>>) -> Span<Int> {
  ref.value.value.span
}

// FIXME: A tuple element of the referent is within the referent's borrow scope, so the span could inherit the Ref's
// dependence. Neither SILGen nor the derivation follows a tuple element after the dereference.
@_lifetime(copy ref)
func refValueTupleElement(_ ref: Ref<([Int], Int)>) -> Span<Int> { // expected-note {{it depends on the lifetime of argument 'ref'}}
  ref.value.0.span // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

// Arguments and method 'self' borrow the referent in place, like the base of a getter.

@_lifetime(borrow items)
func spanOf(_ items: borrowing [Int]) -> Span<Int> { items.span }

@_lifetime(copy ref)
func refValueArgument(_ ref: Ref<[Int]>) -> Span<Int> {
  spanOf(ref.value)
}

extension ItemsAndCount {
  @_lifetime(borrow self)
  func itemsSpan() -> Span<Int> { items.span }
}

@_lifetime(copy ref)
func refValueMethod(_ ref: Ref<ItemsAndCount>) -> Span<Int> {
  ref.value.itemsSpan()
}

// A value yielded from a coroutine on the referent depends on the coroutine, not on the Ref.

extension ItemsAndCount {
  var yieldedSpan: Span<Int> {
    @_lifetime(borrow self)
    _read { yield items.span }
  }
}

func refValueYieldInScope(_ ref: Ref<ItemsAndCount>) -> Int {
  ref.value.yieldedSpan[0]
}

@_lifetime(copy ref)
func refValueYieldEscapes(_ ref: Ref<ItemsAndCount>) -> Span<Int> {
  ref.value.yieldedSpan // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1{{it depends on the lifetime of this parent value}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

// Only the referent is borrowed in place, so the access to 'local' ends before the call, and the referent may be
// borrowed while 'local' is modified.

@_lifetime(copy ref)
func varRefValue(_ ref: Ref<[Int]>) -> Span<Int> {
  var local = ref
  local = ref
  return local.value.span
}

@_lifetime(ref: copy ref)
func replaceRef(_ span: Span<Int>, _ ref: inout Ref<[Int]>) {}

func refValueWithInoutRef(_ ref: Ref<[Int]>) {
  var local = ref
  replaceRef(local.value.span, &local)
}

struct RefHolder: ~Escapable {
  let base: Ref<[Int]>
  var view: Span<Int>

  @_lifetime(copy base)
  init(base: Ref<[Int]>) {
    self.base = base
    self.view = Span()
  }

  @_lifetime(self: copy self)
  mutating func refresh() {
    view = base.value.span
  }
}

// The move checker rewrites the assignment to 'view' into destroy_addr + store [init].
struct NoncopyableRefHolder: ~Escapable, ~Copyable {
  let base: Ref<[Int]>
  var view: Span<Int>

  @_lifetime(copy base)
  init(base: Ref<[Int]>) {
    self.base = base
    self.view = Span()
  }

  @_lifetime(self: copy self)
  mutating func refresh() {
    view = base.value.span
  }
}

// LifetimeDependenceScopeFixup extends the access to 'array' over the span's uses.
func refValueUsedInScope() -> Int {
  var array = [1, 2, 3]
  let first: Int
  do {
    let ref = Ref(array)
    let span = ref.value.span
    first = span[0]
  }
  array.append(4)
  return first
}

// The span outlives the Ref but not 'array'.
func refValueOutlivesRef() -> Int {
  var array = [1, 2, 3]
  array.append(4)
  let span: Span<Int>
  do {
    let ref = Ref(array)
    span = ref.value.span
  }
  return span[0]
}

// MARK: - Span subscripts

// rdar://178846338: Span's element subscripts return memory outside the Span. A value borrowed through them inherits
// the Span's dependence.

@_lifetime(borrow span)
func refOfFirstBorrowing<T: ~Copyable>(_ span: borrowing Span<T>) -> Ref<T> {
  Ref(span[0])
}

@_lifetime(copy span)
func refOfFirstCopying<T: ~Copyable>(_ span: Span<T>) -> Ref<T> {
  Ref(span[0])
}

@_lifetime(copy span)
func spanElementSpan(_ span: Span<[Int]>) -> Span<Int> {
  span[0].span
}

@_lifetime(copy span)
func spanUncheckedElementSpan(_ span: Span<[Int]>) -> Span<Int> {
  unsafe span[unchecked: 0].span
}

@_lifetime(copy span)
func spanElementBorrowAccessor(_ span: Span<GuaranteedBox>) -> Span<Int> {
  span[0].array.span
}

@_lifetime(copy span)
func spanElementMethod(_ span: Span<ItemsAndCount>) -> Span<Int> {
  span[0].itemsSpan()
}

// MARK: - Rejected

// The base is a local: the accessor's result is only valid while that local is,
// so the dependent value cannot outlive the function. `other` gives the result
// something to depend on, so the only error is the escape itself.
@_lifetime(borrow other)
func escapingLocal(_ other: Holder) -> Span<Int> {
  let local = Holder(wrapped: Wrapped())
  return local.wrapped.span // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on the lifetime of variable 'local'}}
  // expected-note @-2 {{this use causes the lifetime-dependent value to escape}}
}

struct DependentBox<T: ~Escapable>: ~Escapable {
  var t: T

  @_lifetime(copy t)
  init(_ t: consuming T) { self.t = t }

  var inner: T {
    @_lifetime(copy self)
    borrow { return t }
  }
}

// The accessor's address result is within the memory of its @in_guaranteed 'self', so the result depends on 'x', not
// on 'y'.
@_lifetime(copy y)
func escapingAccessorAddressResult<T: ~Escapable>(
  _ x: borrowing DependentBox<T>, // expected-error {{lifetime-dependent variable 'x' escapes its scope}}
  // expected-note @-1 {{it depends on the lifetime of argument 'x'}}
  _ y: borrowing DependentBox<T>
) -> T {
  return x.inner // expected-note {{this use causes the lifetime-dependent value to escape}}
}

// The same, when 'self' is a local variable.
@_lifetime(copy y)
func escapingAccessorAddressResultOfLocal<T: ~Escapable>(
  _ x: consuming DependentBox<T>, // expected-note {{it depends on the lifetime of argument 'x'}}
  _ y: borrowing DependentBox<T>
) -> T {
  let local = x // expected-error {{lifetime-dependent variable 'local' escapes its scope}}
  return local.inner // expected-note {{this use causes the lifetime-dependent value to escape}}
}

// A value borrowed through PointerRef.value depends on 'ref', not 'other'.
@_lifetime(borrow other)
func noncopyableReferentWrongDependence(_ ref: PointerRef<NCItems>, _ other: borrowing [Int]) -> Span<Int> {
  // expected-note @-1 {{it depends on the lifetime of argument 'ref'}}
  ref.value.span // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

@_lifetime(borrow other)
func noncopyableReferentMethodWrongDependence(_ ref: PointerRef<NCItems>, _ other: borrowing [Int]) -> Span<Int> {
  // expected-note @-1 {{it depends on the lifetime of argument 'ref'}}
  ref.value.itemsSpan() // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

// A value borrowed through ObjectRef.value depends on 'ref', not 'other'.
@_lifetime(borrow other)
func objectRefWrongDependence(_ ref: ObjectRef, _ other: borrowing [Int]) -> Span<Int> {
  // expected-note @-1 {{it depends on the lifetime of argument 'ref'}}
  ref.value.items.span // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

// A value borrowed through Ref.value depends on 'ref', not 'other'.
@_lifetime(borrow other)
func refArgumentWrongDependence(_ ref: Ref<[Int]>, _ other: borrowing [Int]) -> Span<Int> {
  // expected-note @-1 {{it depends on the lifetime of argument 'ref'}}
  ref.value.span // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

@_lifetime(borrow other)
func noncopyableRefWrongDependence(_ ref: Ref<UniqueArray<Int>>, _ other: borrowing [Int]) -> Span<Int> {
  // expected-note @-1 {{it depends on the lifetime of argument 'ref'}}
  ref.value.span // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

@_lifetime(borrow other)
func refValueArgumentWrongDependence(_ ref: Ref<[Int]>, _ other: borrowing [Int]) -> Span<Int> {
  // expected-note @-1 {{it depends on the lifetime of argument 'ref'}}
  spanOf(ref.value) // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

@_lifetime(borrow other)
func refValueMethodWrongDependence(_ ref: Ref<ItemsAndCount>, _ other: borrowing [Int]) -> Span<Int> {
  // expected-note @-1 {{it depends on the lifetime of argument 'ref'}}
  ref.value.itemsSpan() // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

@_lifetime(borrow other)
func refValueBorrowAccessorWrongDependence(_ ref: Ref<GuaranteedBox>, _ other: borrowing [Int]) -> Span<Int> {
  // expected-note @-1 {{it depends on the lifetime of argument 'ref'}}
  ref.value.array.span // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

@_lifetime(borrow other)
func refValueAddressBorrowAccessorWrongDependence(_ ref: Ref<GenericBox<[Int]>>, _ other: borrowing [Int]) -> Span<Int> {
  // expected-note @-1 {{it depends on the lifetime of argument 'ref'}}
  ref.value.value.span // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

// The access to a MutableSpan enforces exclusivity on its elements, so they remain scoped to the MutableSpan.
@_lifetime(copy span)
func mutableSpanElementSpan(_ span: borrowing MutableSpan<[Int]>) -> Span<Int> {
  // expected-note @-1 {{it depends on the lifetime of argument 'span'}}
  span[0].span // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

// A value borrowed through a Span subscript depends on 'span', not 'other'.
@_lifetime(borrow other)
func spanElementWrongDependence(_ span: Span<[Int]>, _ other: borrowing [Int]) -> Span<Int> {
  // expected-note @-1 {{it depends on the lifetime of argument 'span'}}
  span[0].span // expected-error {{lifetime-dependent value escapes its scope}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

// A value borrowed through Ref.value inherits the Ref's dependence on 'local'.
@_lifetime(borrow other)
func refOfLocalEscapes(_ other: borrowing [Int]) -> Span<Int> {
  let local = [1, 2, 3] // expected-note {{it depends on the lifetime of variable 'local'}}
  return Ref(local).value.span // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{this use causes the lifetime-dependent value to escape}}
}

// The access to 'array' must cover the span's last use, so it conflicts with the mutation.
func refValueUsedAfterMutation() -> Int {
  var array = [1, 2, 3]
  let span: Span<Int>
  do {
    let ref = Ref(array) // expected-note {{conflicting access is here}}
    span = ref.value.span
  }
  array.append(4) // expected-error {{overlapping accesses to 'array', but modification requires exclusive access; consider copying to a local variable}}
  return span[0]
}

// A span of the referent is used during the call, so the access to 'array' must cover the call.

func takeSpanAndInout(_ span: Span<Int>, _ array: inout [Int]) {}
func takeSpanAndClosure(_ span: Span<Int>, _ modify: () -> ()) {}

func refValueSpanWithInoutOwner() {
  var array = [1, 2, 3]
  let ref = Ref(array) // expected-note {{conflicting access is here}}
  takeSpanAndInout(ref.value.span, &array) // expected-error {{overlapping accesses to 'array', but modification requires exclusive access; consider copying to a local variable}}
}

func temporaryRefValueSpanWithInoutOwner() {
  var array = [1, 2, 3]
  takeSpanAndInout(Ref(array).value.span, &array) // expected-error {{overlapping accesses to 'array', but modification requires exclusive access; consider copying to a local variable}} expected-note {{conflicting access is here}}
}

func refValueSpanWithCapturingClosure() {
  var array = [1, 2, 3]
  let ref = Ref(array) // expected-note {{conflicting access is here}}
  takeSpanAndClosure(ref.value.span) { array.append(4) } // expected-error {{overlapping accesses to 'array', but modification requires exclusive access; consider copying to a local variable}}
}

func takeSpanAndInoutMatrix(_ span: Span<Int>, _ matrix: inout [[Int]]) {}

func spanElementSpanWithInoutOwner() {
  var matrix = [[1], [2]]
  takeSpanAndInoutMatrix(matrix.span[0].span, &matrix) // expected-error {{overlapping accesses to 'matrix', but modification requires exclusive access; consider copying to a local variable}} expected-note {{conflicting access is here}}
}

// Nothing depends on a by-value argument, so the referent is copied, and the access to the owner ends before the call.

func takeValueAndInout(_ items: [Int], _ array: inout [Int]) {}

func temporaryRefValueWithInoutOwner() {
  var array = [1, 2, 3]
  takeValueAndInout(Ref(array).value, &array)
}

func temporaryRefValueWithMutatingMethod() {
  var string = "abc"
  string.append(Ref(string).value)
}

func takeRowAndInoutMatrix(_ row: [Int], _ matrix: inout [[Int]]) {}

func spanElementWithInoutOwner() {
  var matrix = [[1], [2]]
  takeRowAndInoutMatrix(matrix.span[0], &matrix)
}

func spanElementWithMutatingMethod() {
  var names = ["a", "b"]
  names[1].append(names.span[0])
}

// A copy of the referent is independent, so the access to 'array' ends before the call.
func copiedRefValueWithInoutOwner() {
  var array = [1, 2, 3]
  let copy: [Int]
  do {
    let ref = Ref(array)
    copy = ref.value
  }
  takeValueAndInout(copy, &array)
}

struct Composite: ~Copyable {
  var items: UniqueArray<UniqueArray<Int>>

  // Lifetime dependent value derived from a subscript implemented via borrow accessor with @guaranteed_address
  @_lifetime(borrow self)
  func check(at index: Int) -> Span<Int> {
    self.items[index].span
  }

  // Lifetime dependent value derived from a subscript implemented via mutate accessor
  @_lifetime(&self)
  mutating func checkMutable(at index: Int) -> MutableSpan<Int> {
    self.items[index].mutableSpan
  }
}
