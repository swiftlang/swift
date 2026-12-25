// RUN: %target-swift-emit-silgen -module-name test \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -enable-experimental-feature AddressableTypes \
// RUN:   -enable-experimental-feature AddressableParameters %s | %FileCheck %s

// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_feature_AddressableTypes
// REQUIRES: swift_feature_AddressableParameters

struct View: ~Escapable {
  var p: Int32

  @_lifetime(immortal)
  init() { p = 0 }

  var isEmpty: Bool { p == 0 }

  @_lifetime(immortal)
  borrowing func detached(_ n: Int32) -> View { View() }
}

final class Token {}

@_addressableForDependencies
struct Base {
  var token: Token

  var view: View {
    @_lifetime(borrow self)
    borrowing get { _overrideLifetime(View(), borrowing: self) }
  }

  @_lifetime(borrow self)
  borrowing func makeView() -> View {
    _overrideLifetime(View(), borrowing: self)
  }

  @_lifetime(&self)
  mutating func makeMutableView() -> View {
    _overrideLifetime(View(), mutating: &self)
  }
}

struct Outer {
  var base: Base?
}

struct Consuming: ~Copyable {
  var token: Token

  var view: View {
    @_lifetime(immortal)
    consuming get { View() }
  }
}

@_addressableForDependencies
struct CopyableConsuming {
  var token: Token

  var view: View {
    @_lifetime(immortal)
    consuming get { View() }
  }
}

@_addressableForDependencies
struct Detached {
  var token: Token

  var view: View {
    @_lifetime(immortal)
    borrowing get { View() }
  }
}

struct ExplicitAddr {
  var token: Token

  @_addressableSelf
  @_lifetime(immortal)
  borrowing func makeView() -> View { View() }
}

// A base with no addressable storage.
struct NoAddr {
  var n: Int32

  var view: View {
    @_lifetime(borrow self)
    borrowing get { _overrideLifetime(View(), borrowing: self) }
  }
}

func f(_ s: View?) {}

func g(_ s: View) {}

// The wrapped value of a chain with an Escapable result is copied.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test8consumed{{.*}} : $@convention(thin) (@guaranteed Optional<Base>) -> Optional<Bool> {
// CHECK:         [[COPY:%.*]] = copy_value %0
// CHECK:         switch_enum [[COPY]]
// CHECK-NOT:     unchecked_inplace_enum_data_addr
// CHECK:         [[BORROW:%.*]] = store_borrow
// CHECK:         apply {{%.*}}([[BORROW]]) : $@convention(method) (@in_guaranteed Base) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test8consumed{{.*}}'
func consumed(_ b: Base?) -> Bool? {
  b?.view.isEmpty
}

// The wrapped value of a forced chain is copied.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test11forcedChain{{.*}} : $@convention(thin) (@guaranteed Optional<Base>) -> () {
// CHECK:         [[COPY:%.*]] = copy_value %0
// CHECK:         switch_enum [[COPY]]
// CHECK-NOT:     unchecked_inplace_enum_data_addr
// CHECK:         [[BORROW:%.*]] = store_borrow
// CHECK:         apply {{%.*}}([[BORROW]]) : $@convention(method) (@in_guaranteed Base) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test11forcedChain{{.*}}'
func forcedChain(_ b: Base?) {
  g((b?.view)!)
}

struct Table {
  var base: UnsafePointer<Base?>

  subscript(i: Int) -> Base? {
    unsafeAddress { base + i }
  }
}

func index() -> Int { 0 }

// CHECK-LABEL: sil hidden [ossa] @$s4test15forcedSubscript{{.*}} : $@convention(thin) (Table) -> () {
// CHECK:         function_ref @$s4test5indexSiyF
// CHECK-NOT:     function_ref @$s4test5indexSiyF
// CHECK-LABEL: } // end sil function '$s4test15forcedSubscript{{.*}}'
func forcedSubscript(_ t: Table) {
  g((t[index()]?.view)!)
}

// A method call borrows the optional in place.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test10methodCall{{.*}} : $@convention(thin) (@guaranteed Optional<Base>) -> () {
// CHECK:         [[BORROW:%.*]] = store_borrow %0 to
// CHECK:         select_enum_addr [[BORROW]]
// CHECK-NOT:     copy_value
// CHECK:         [[BASE:%.*]] = unchecked_inplace_enum_data_addr [[BORROW]]
// CHECK:         apply {{%.*}}([[BASE]]) : $@convention(method) (@in_guaranteed Base) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test10methodCall{{.*}}'
func methodCall(_ b: Base?) {
  f(b?.makeView())
}

// The move-only wrapper of a `borrowing` parameter is removed before the
// optional is tested.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test14borrowingParam{{.*}} : $@convention(thin) (@guaranteed Optional<Base>) -> () {
// CHECK:         [[STORE:%.*]] = store_borrow
// CHECK:         [[WRAPPED:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[STORE]]
// CHECK:         [[BORROW:%.*]] = moveonlywrapper_to_copyable_addr [[WRAPPED]]
// CHECK:         select_enum_addr [[BORROW]]
// CHECK:         [[BASE:%.*]] = unchecked_inplace_enum_data_addr [[BORROW]]
// CHECK:         apply {{%.*}}([[BASE]]) : $@convention(method) (@in_guaranteed Base) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test14borrowingParam{{.*}}'
func borrowingParam(_ b: borrowing Base?) {
  f(b?.view)
}

// The read access to an `inout` optional ends on both branches.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test9inoutBase{{.*}} : $@convention(thin) (@inout Optional<Base>) -> () {
// CHECK:         [[ACCESS:%.*]] = begin_access [read] {{.*}} %0
// CHECK:         select_enum_addr [[ACCESS]]
// CHECK:         cond_br {{%.*}}, [[SOME:bb[0-9]+]], [[NONE:bb[0-9]+]]
// CHECK:       [[SOME]]:
// CHECK:         [[BASE:%.*]] = unchecked_inplace_enum_data_addr [[ACCESS]]
// CHECK:         apply {{%.*}}([[BASE]]) : $@convention(method) (@in_guaranteed Base) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK:         end_access [[ACCESS]]
// CHECK:       [[NONE]]:
// CHECK-NEXT:    end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s4test9inoutBase{{.*}}'
func inoutBase(_ b: inout Base?) {
  f(b?.view)
}

// A mutating method takes a modify access.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test14mutatingMethod{{.*}} : $@convention(thin) (@inout Optional<Base>) -> () {
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] {{.*}} %0
// CHECK:         select_enum_addr [[ACCESS]]
// CHECK:         cond_br {{%.*}}, [[SOME:bb[0-9]+]], [[NONE:bb[0-9]+]]
// CHECK:       [[SOME]]:
// CHECK:         [[BASE:%.*]] = unchecked_inplace_enum_data_addr [[ACCESS]]
// CHECK:         apply {{%.*}}([[BASE]]) : $@convention(method) (@inout Base) ->
// CHECK:         end_access [[ACCESS]]
// CHECK:       [[NONE]]:
// CHECK-NEXT:    end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s4test14mutatingMethod{{.*}}'
func mutatingMethod(_ b: inout Base?) {
  f(b?.makeMutableView())
}

// Both levels of a nested chain branch to the same failure block.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test6nested{{.*}} : $@convention(thin) (@guaranteed Optional<Outer>) -> () {
// CHECK:         [[BORROW:%.*]] = store_borrow %0 to
// CHECK:         select_enum_addr [[BORROW]]
// CHECK:         cond_br {{%.*}}, [[SOME1:bb[0-9]+]], [[NONE1:bb[0-9]+]]
// CHECK:       [[NONE1]]:
// CHECK-NEXT:    br [[FAIL:bb[0-9]+]]
// CHECK:       [[SOME1]]:
// CHECK:         [[OUTER:%.*]] = unchecked_inplace_enum_data_addr [[BORROW]]
// CHECK:         [[INNER:%.*]] = struct_element_addr [[OUTER]], #Outer.base
// CHECK:         select_enum_addr [[INNER]]
// CHECK:         cond_br {{%.*}}, [[SOME2:bb[0-9]+]], [[NONE2:bb[0-9]+]]
// CHECK:       [[NONE2]]:
// CHECK-NEXT:    br [[FAIL]]
// CHECK:       [[SOME2]]:
// CHECK-NOT:     copy_value
// CHECK:         [[BASE:%.*]] = unchecked_inplace_enum_data_addr [[INNER]]
// CHECK:         apply {{%.*}}([[BASE]]) : $@convention(method) (@in_guaranteed Base) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test6nested{{.*}}'
func nested(_ o: Outer?) {
  f(o?.base?.view)
}

// The wrapped value is copied when the result does not depend on it.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test14detachedGetter{{.*}} : $@convention(thin) (@inout Optional<Detached>) -> () {
// CHECK:         [[ACCESS:%.*]] = begin_access [read] {{.*}} %0
// CHECK:         [[PAYLOAD:%.*]] = unchecked_inplace_enum_data_addr [[ACCESS]]
// CHECK:         {{%.*}} = load [copy] [[PAYLOAD]]
// CHECK-NEXT:    end_access [[ACCESS]]
// CHECK:         apply {{%.*}}({{%.*}}) : $@convention(method) (@guaranteed Detached) -> @lifetime(immortal) @owned View
// CHECK-LABEL: } // end sil function '$s4test14detachedGetter{{.*}}'
func detachedGetter(_ b: inout Detached?) {
  f(b?.view)
}

// CHECK-LABEL: sil hidden [ossa] @$s4test14detachedMethod{{.*}} : $@convention(thin) (@inout Optional<ExplicitAddr>) -> () {
// CHECK:         [[ACCESS:%.*]] = begin_access [read] {{.*}} %0
// CHECK:         [[PAYLOAD:%.*]] = unchecked_inplace_enum_data_addr [[ACCESS]]
// CHECK:         {{%.*}} = load [copy] [[PAYLOAD]]
// CHECK-NEXT:    end_access [[ACCESS]]
// CHECK:         apply {{%.*}}({{%.*}}) : $@convention(method) (@in_guaranteed ExplicitAddr) -> @lifetime(immortal) @owned View
// CHECK-LABEL: } // end sil function '$s4test14detachedMethod{{.*}}'
func detachedMethod(_ b: inout ExplicitAddr?) {
  f(b?.makeView())
}

// CHECK-LABEL: sil hidden [ossa] @$s4test10droppedHop{{.*}} : $@convention(thin) (@inout Optional<Base>) -> () {
// CHECK:         [[ACCESS:%.*]] = begin_access [read] {{.*}} %0
// CHECK:         [[PAYLOAD:%.*]] = unchecked_inplace_enum_data_addr [[ACCESS]]
// CHECK:         {{%.*}} = load [copy] [[PAYLOAD]]
// CHECK-NEXT:    end_access [[ACCESS]]
// CHECK:         apply {{%.*}}({{%.*}}, {{%.*}}) : $@convention(method) (Int32, @guaranteed View) -> @lifetime(immortal) @owned View
// CHECK-LABEL: } // end sil function '$s4test10droppedHop{{.*}}'
func droppedHop(_ b: inout Base?) {
  f(b?.view.detached(0))
}

// CHECK-LABEL: sil hidden [ossa] @$s4test19droppedHopBorrowing{{.*}} : $@convention(thin) (@guaranteed Optional<Base>) -> () {
// CHECK:         [[PAYLOAD:%.*]] = unchecked_inplace_enum_data_addr
// CHECK-NOT:     load [copy]
// CHECK:         apply {{%.*}}([[PAYLOAD]]) : $@convention(method) (@in_guaranteed Base) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test19droppedHopBorrowing{{.*}}'
func droppedHopBorrowing(_ b: borrowing Base?) {
  f(b?.view.detached(0))
}

struct Failure: Error {
  var base: Base?
}

// A variable bound by a catch clause has no addressable buffer, so the wrapped
// value is copied.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test11catchBinder{{.*}} : $@convention(thin) () -> () {
// CHECK:         switch_enum {{%.*}}, case #Optional.some!enumelt: [[SOME:bb[0-9]+]], case #Optional.none!enumelt: {{bb[0-9]+}}
// CHECK:       [[SOME]]({{.*}} : @owned $Base):
// CHECK-NOT:     unchecked_inplace_enum_data_addr
// CHECK:         store_borrow
// CHECK:         apply {{%.*}}({{%.*}}) : $@convention(method) (@in_guaranteed Base) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test11catchBinder{{.*}}'
func catchBinder() {
  do {
    throw Failure(base: nil)
  } catch let e as Failure {
    f(e.base?.view)
  } catch {}
}

// CHECK-LABEL: sil hidden [ossa] @$s4test6noAddr{{.*}} : $@convention(thin) (Optional<NoAddr>) -> () {
// CHECK:         switch_enum %0, case #Optional.some!enumelt: [[SOME:bb[0-9]+]], case #Optional.none!enumelt: {{bb[0-9]+}}
// CHECK:       [[SOME]]({{.*}} : $NoAddr):
// CHECK-NOT:     store_borrow
// CHECK:         apply {{%.*}}({{%.*}}) : $@convention(method) (NoAddr) -> @lifetime(borrow 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test6noAddr{{.*}}'
func noAddr(_ b: NoAddr?) {
  f(b?.view)
}

protocol P {}

extension P {
  @_lifetime(borrow self)
  func refView() -> View {
    _overrideLifetime(View(), borrowing: self)
  }
}

final class Ref: P {}

// CHECK-LABEL: sil hidden [ossa] @$s4test8weakBase{{.*}} : $@convention(thin) (@guaranteed Ref) -> () {
// CHECK:         load_weak
// CHECK:         apply {{%.*}}<Ref>({{%.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : P> (@in_guaranteed τ_0_0) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test8weakBase{{.*}}'
func weakBase(_ r: Ref) {
  weak var w: Ref? = r
  f(w?.refView())
}

// CHECK-LABEL: sil hidden [ossa] @$s4test11unownedBase{{.*}} : $@convention(thin) (@guaranteed Ref) -> () {
// CHECK:         strong_copy_unmanaged_value
// CHECK:         apply {{%.*}}<Ref>({{%.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : P> (@in_guaranteed τ_0_0) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test11unownedBase{{.*}}'
func unownedBase(_ r: Ref) {
  unowned(unsafe) var u: Ref = r
  f(u.refView())
}

let strongGlobal = Ref()
weak let weakGlobal: Ref? = strongGlobal
unowned(unsafe) let unmanagedGlobal: Ref = strongGlobal

// CHECK-LABEL: sil hidden [ossa] @$s4test14weakGlobalBase{{.*}} : $@convention(thin) () -> () {
// CHECK:         load_weak
// CHECK:         apply {{%.*}}<Ref>({{%.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : P> (@in_guaranteed τ_0_0) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test14weakGlobalBase{{.*}}'
func weakGlobalBase() {
  f(weakGlobal?.refView())
}

// CHECK-LABEL: sil hidden [ossa] @$s4test19unmanagedGlobalBase{{.*}} : $@convention(thin) () -> () {
// CHECK:         strong_copy_unmanaged_value
// CHECK:         apply {{%.*}}<Ref>({{%.*}}) : $@convention(method) <τ_0_0 where τ_0_0 : P> (@in_guaranteed τ_0_0) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK-LABEL: } // end sil function '$s4test19unmanagedGlobalBase{{.*}}'
func unmanagedGlobalBase() {
  f(unmanagedGlobal.refView())
}

// A consuming accessor takes its base by value.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test15consumingGetter{{.*}} : $@convention(thin) () -> () {
// CHECK-NOT:     unchecked_inplace_enum_data_addr
// CHECK:         switch_enum
// CHECK:         apply {{%.*}}({{%.*}}) : $@convention(method) (@owned Consuming) -> @lifetime(immortal) @owned View
// CHECK-LABEL: } // end sil function '$s4test15consumingGetter{{.*}}'
func consumingGetter() {
  let b: Consuming? = Consuming(token: Token())
  f(b?.view)
}

// The copy of a `borrowing` optional's wrapped value is visible to the move
// checker.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test23consumingGetterCopyable{{.*}} : $@convention(thin) (@guaranteed Optional<CopyableConsuming>) -> () {
// CHECK-NOT:     unchecked_inplace_enum_data_addr
// CHECK:         [[MARKED:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign]
// CHECK:         [[BORROW:%.*]] = begin_borrow [[MARKED]]
// CHECK:         [[COPY:%.*]] = copy_value [[BORROW]]
// CHECK:         [[PAYLOAD:%.*]] = moveonlywrapper_to_copyable [owned] [[COPY]]
// CHECK:         switch_enum [[PAYLOAD]]
// CHECK:         apply {{%.*}}({{%.*}}) : $@convention(method) (@owned CopyableConsuming) -> @lifetime(immortal) @owned View
// CHECK-LABEL: } // end sil function '$s4test23consumingGetterCopyable{{.*}}'
func consumingGetterCopyable(_ b: borrowing CopyableConsuming?) {
  f(b?.view)
}

protocol Consumer {
  @_addressableSelf @_lifetime(immortal) consuming func consume() -> View
}

// A consuming addressable parameter receives a copy of the wrapped value.
//
// CHECK-LABEL: sil hidden [ossa] @$s4test20consumingAddressable{{.*}} : $@convention(thin) <T where T : Consumer> (@in_guaranteed Optional<T>) -> () {
// CHECK:         [[COPY:%.*]] = alloc_stack $Optional<T>
// CHECK:         copy_addr %0 to [init] [[COPY]]
// CHECK:         switch_enum_addr [[COPY]]
// CHECK:         [[WRAPPED:%.*]] = unchecked_inplace_enum_data_addr [[COPY]]
// CHECK:         apply {{%.*}}<T>([[WRAPPED]]) : $@convention(witness_method: Consumer) <τ_0_0 where τ_0_0 : Consumer> (@in τ_0_0) -> @lifetime(immortal) @owned View
// CHECK-LABEL: } // end sil function '$s4test20consumingAddressable{{.*}}'
func consumingAddressable<T: Consumer>(_ t: T?) {
  f(t?.consume())
}
