// RUN: %target-swift-emit-silgen-ossa -o /dev/null -enable-sil-opaque-values -Xllvm -sil-print-types -enable-experimental-feature OnceFunctions %s
// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-experimental-feature OnceFunctions %s | %FileCheck %s

// REQUIRES: swift_feature_OnceFunctions

func makeClosure() -> @callable(once) () -> Void {
  return {}
}

// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr18testCallAtMostOnceyyyyXEOonF : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK: bb0([[F:%.*]] : @owned $@noescape @callable(once) @callee_owned () -> ()):
// CHECK:  [[LOCAL:%.*]] = alloc_box ${ let @callable(once) @callee_owned () -> () }, let, name "local"
// CHECK:  [[CLOSURE_REF:%.*]] = function_ref @$s18callable_once_attr18testCallAtMostOnceyyyyXEOonFyyXOofU_ : $@convention(thin) () -> ()
// CHECK:  [[CLOSURE_CALLED_ONCE:%.*]] = thin_to_thick_function [[CLOSURE_REF]] : $@convention(thin) () -> () to $@callable(once) @callee_owned () -> ()
// CHECK: } // end sil function '$s18callable_once_attr18testCallAtMostOnceyyyyXEOonF'
func testCallAtMostOnce(_ f: @callable(once) () -> Void) {
  let local: @callable(once) () -> Void = {}
  _ = local
}

// The execution semantics of a parameter are part of its mangling, so these
// overloads don't collide with the `__owned` overloads of the plain function
// types.
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr13ownedOverloadyyyyXEnF :
func ownedOverload(_ f: __owned () -> Void) {}
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr13ownedOverloadyyyyXEOonF :
func ownedOverload(_ f: @callable(once) () -> Void) { f() }
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr24ownedAutoclosureOverloadyySiyXKnF :
func ownedAutoclosureOverload(_ f: __owned @autoclosure () -> Int) {}
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr24ownedAutoclosureOverloadyySiyXKOonF :
func ownedAutoclosureOverload(_ f: @autoclosure @callable(once) () -> Int) { _ = f() }
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr32ownedEscapingAutoclosureOverloadyySiyXAnF :
func ownedEscapingAutoclosureOverload(_ f: __owned @escaping @autoclosure () -> Int) {}
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr32ownedEscapingAutoclosureOverloadyySiyXAOonF :
func ownedEscapingAutoclosureOverload(_ f: @escaping @autoclosure @callable(once) () -> Int) { _ = f() }

func run() {
  // CHECK-LABEL: sil private [closure] [ossa] @$s18callable_once_attr3runyyFyyXEOofU_ : $@convention(thin) () -> ()
  testCallAtMostOnce { }
}

// `@escaping` at-most-once parameters keep `@callee_owned` (no `@noescape`)
// throughout - contrast with `testCallAtMostOnce` above, where `f` is implicitly
// `@noescape` and every occurrence of its type carries that annotation.
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr26testCallAtMostOnceEscapingyyyyXOonF : $@convention(thin) (@owned @callable(once) @callee_owned () -> ()) -> () {
// CHECK: bb0([[F:%.*]] : @owned $@callable(once) @callee_owned () -> ()):
// CHECK:  [[LOCAL:%.*]] = alloc_box ${ let @callable(once) @callee_owned () -> () }, let, name "local"
// CHECK:  [[CLOSURE_REF:%.*]] = function_ref @$s18callable_once_attr26testCallAtMostOnceEscapingyyyyXOonFyyXOofU_ : $@convention(thin) () -> ()
// CHECK:  [[CLOSURE_CALLED_ONCE:%.*]] = thin_to_thick_function [[CLOSURE_REF]] : $@convention(thin) () -> () to $@callable(once) @callee_owned () -> ()
// CHECK: } // end sil function '$s18callable_once_attr26testCallAtMostOnceEscapingyyyyXOonF'
func testCallAtMostOnceEscaping(_ f: @escaping @callable(once) () -> Void) {
  let local: @callable(once) () -> Void = {}
  _ = local
}

// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr22testClosureWithCapture1fyyyXEOon_tF : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK: bb0([[F:%.*]] : @owned $@noescape @callable(once) @callee_owned () -> ()):
// CHECK:  [[FN_MOVE:%.*]] = move_value [lexical] [[F]] : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[FN:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[FN_MOVE]] : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[G_PROJ:%.*]] = project_box {{.*}} : ${ let @callable(once) @callee_owned () -> () }, 0
// CHECK:  [[CLOSURE_REF:%.*]] = function_ref @$s18callable_once_attr22testClosureWithCapture1fyyyXEOon_tFyyXOofU_ : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> ()
// CHECK:  [[FN_VALUE:%.*]] = copy_value [[FN]] : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[CLOSURE_WITH_CAPTURE:%.*]] = partial_apply [called_at_most_once] [[CLOSURE_REF]]([[FN_VALUE]]) : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> ()
// CHECK:  store [[CLOSURE_WITH_CAPTURE]] to [init] [[G_PROJ]]
// CHECK:  [[X_BOX:%.*]] = alloc_box ${ let @callable(once) @callee_owned () -> () }, let, name "x"
// CHECK:  [[BORROWED_X_BOX:%.*]] = begin_borrow [lexical] [var_decl] [[X_BOX]] : ${ let @callable(once) @callee_owned () -> () }
// CHECK:  [[X_PROJ:%.*]] = project_box [[BORROWED_X_BOX]] : ${ let @callable(once) @callee_owned () -> () }
// CHECK:  [[G_ADDR:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[G_PROJ]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[G_FAKE_COPY:%.*]] = load [copy] [[G_ADDR]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  store [[G_FAKE_COPY]] to [init] [[X_PROJ]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[X_ADDR:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[X_PROJ]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[X_FAKE_COPY:%.*]] = load [copy] [[X_ADDR]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  apply [[X_FAKE_COPY]]() : $@callable(once) @callee_owned () -> ()
// CHECK: } // end sil function '$s18callable_once_attr22testClosureWithCapture1fyyyXEOon_tF'

// Make sure that the closure binds the capture as a `consumable_and_assignable`
// value instead of storing it to memory.
// CHECK-LABEL: sil private [closure] [ossa] @$s18callable_once_attr22testClosureWithCapture1fyyyXEOon_tFyyXOofU_ : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK: bb0([[F_CAPTURE:%.*]] : @closureCapture @owned $@noescape @callable(once) @callee_owned () -> ()):
// CHECK-NOT: alloc_stack
// CHECK:  [[F_MOVE:%.*]] = move_value [lexical] [[F_CAPTURE]] : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[F:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[F_MOVE]] : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[F_BORROW:%.*]] = begin_borrow [[F]] : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[F_FAKE_COPY:%.*]] = copy_value [[F_BORROW]] : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  apply [[F_FAKE_COPY]]() : $@noescape @callable(once) @callee_owned () -> ()
// CHECK: } // end sil function '$s18callable_once_attr22testClosureWithCapture1fyyyXEOon_tFyyXOofU_'
func testClosureWithCapture(f: @callable(once) () -> Void) {
  let g = { @callable(once) in f() }
  let x = g
  x()
}

// Captured `var`s go through the same "move at formation" path as `let`s:
// forming `g` takes `f`'s current value out of its box via
// [no_consume_or_assign] + load [take], which MandatoryAllocBoxToStack permits
// once it promotes the box. Reassigning `f` afterward uses
// [consumable_and_assignable] -- at-most-once values always have
// consuming semantics, even for a plain overwrite -- and does not disturb
// the value already moved into `g`.
//
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr25testClosureWithVarCaptureyyyyXOonF : $@convention(thin) (@owned @callable(once) @callee_owned () -> ()) -> () {
// CHECK: bb0([[F_PARAM:%.*]] : @owned $@callable(once) @callee_owned () -> ()):
// CHECK:  [[F_PARAM_BOX:%.*]] = alloc_box ${ var @callable(once) @callee_owned () -> () }, var, name "f"
// CHECK:  [[F_PARAM_BORROW:%.*]] = begin_borrow [lexical] [var_decl] [[F_PARAM_BOX]] : ${ var @callable(once) @callee_owned () -> () }
// CHECK:  [[F_PARAM_PROJ:%.*]] = project_box [[F_PARAM_BORROW]] : ${ var @callable(once) @callee_owned () -> () }, 0
// CHECK:  store [[F_PARAM]] to [init] [[F_PARAM_PROJ]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[F_BOX:%.*]] = alloc_box ${ var @callable(once) @callee_owned () -> () }, var, name "f"
// CHECK:  [[F_BORROW:%.*]] = begin_borrow [lexical] [var_decl] [[F_BOX]] : ${ var @callable(once) @callee_owned () -> () }
// CHECK:  [[F_PROJ:%.*]] = project_box [[F_BORROW]] : ${ var @callable(once) @callee_owned () -> () }, 0
// CHECK:  [[F_PARAM_READ:%.*]] = begin_access [read] [unknown] [[F_PARAM_PROJ]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[F_PARAM_ADDR:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[F_PARAM_READ]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  copy_addr [[F_PARAM_ADDR]] to [init] [[F_PROJ]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[G_PROJ:%.*]] = project_box {{.*}} : ${ let @callable(once) @callee_owned () -> () }, 0
// CHECK:  [[F_TAKE_ADDR:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[F_PROJ]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[F_VALUE:%.*]] = load [take] [[F_TAKE_ADDR]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[CLOSURE:%.*]] = partial_apply [called_at_most_once] {{.*}}([[F_VALUE]]) : $@convention(thin) (@owned @callable(once) @callee_owned () -> ()) -> ()
// CHECK:  store [[CLOSURE]] to [init] [[G_PROJ]]
// CHECK:  [[NEW_VALUE:%.*]] = apply {{.*}}() : $@convention(thin) () -> @owned @callable(once) @callee_owned () -> ()
// CHECK:  [[F_ACCESS:%.*]] = begin_access [modify] [unknown] [[F_PROJ]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[F_WRITE_ADDR:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[F_ACCESS]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  assign [[NEW_VALUE]] to [[F_WRITE_ADDR]] : $*@callable(once) @callee_owned () -> ()
// CHECK: } // end sil function '$s18callable_once_attr25testClosureWithVarCaptureyyyyXOonF'

// The closure body's own capture is rebound into a local `var` via a fresh
// `alloc_stack`, not a box - it never escapes further, so there's nothing to
// promote from a box in the first place.
// CHECK-LABEL: sil private [closure] [ossa] @$s18callable_once_attr25testClosureWithVarCaptureyyyyXOonFyyXOofU_ : $@convention(thin) (@owned @callable(once) @callee_owned () -> ()) -> () {
// CHECK: bb0([[F_CAPTURE:%.*]] : @closureCapture @owned $@callable(once) @callee_owned () -> ()):
// CHECK:  [[F_STACK:%.*]] = alloc_stack $@callable(once) @callee_owned () -> (), var, name "f"
// CHECK:  [[F_INIT_ADDR:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[F_STACK]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  store [[F_CAPTURE]] to [init] [[F_INIT_ADDR]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[F_ADDR:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[F_INIT_ADDR]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[F_READ:%.*]] = begin_access [read] [unknown] [[F_ADDR]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  [[F_FAKE_COPY:%.*]] = load [copy] [[F_READ]] : $*@callable(once) @callee_owned () -> ()
// CHECK:  apply [[F_FAKE_COPY]]() : $@callable(once) @callee_owned () -> ()
// CHECK: } // end sil function '$s18callable_once_attr25testClosureWithVarCaptureyyyyXOonFyyXOofU_'
func testClosureWithVarCapture(_ f: @escaping @callable(once) () -> Void) {
  var f = f
  let g = { @callable(once) in f() }
  f = makeClosure()
  g()
  f()
}

// Contrast with an ordinary copyable `var` captured by the same closure:
// `count`'s box is captured *by reference* (via `copy_value` on the box
// itself, keeping by-reference semantics so later reads/writes through
// `count` in the closure and the enclosing function stay in sync), while `f`
// is a value whose copy the closure takes when its literal is formed, which the
// move checker turns into a move.
//
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr21testMixedCaptureKindsyyyyXEOonF : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK:  [[F:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] {{%.*}} : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[COUNT_BOX:%.*]] = alloc_box ${ var Int }, var, name "count"
// CHECK:  [[COUNT_BORROW:%.*]] = begin_borrow [var_decl] [[COUNT_BOX]] : ${ var Int }
// CHECK:  [[COUNT_BOX_COPY:%.*]] = copy_value [[COUNT_BORROW]] : ${ var Int }
// CHECK:  [[F_VALUE:%.*]] = copy_value [[F]] : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  partial_apply [called_at_most_once] {{.*}}([[COUNT_BOX_COPY]], [[F_VALUE]]) : $@convention(thin) (@guaranteed { var Int }, @owned @noescape @callable(once) @callee_owned () -> ()) -> ()
// CHECK: } // end sil function '$s18callable_once_attr21testMixedCaptureKindsyyyyXEOonF'

// CHECK-LABEL: sil private [closure] [ossa] @$s18callable_once_attr21testMixedCaptureKindsyyyyXEOonFyyXOofU_ : $@convention(thin) (@guaranteed { var Int }, @owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK: bb0([[COUNT_CAPTURE:%.*]] : @closureCapture @guaranteed ${ var Int }, [[F_CAPTURE:%.*]] : @closureCapture @owned $@noescape @callable(once) @callee_owned () -> ()):
// CHECK:  [[COUNT_PROJ:%.*]] = project_box [[COUNT_CAPTURE]] : ${ var Int }, 0
// CHECK:  [[F_MOVE:%.*]] = move_value [lexical] [[F_CAPTURE]] : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  mark_unresolved_non_copyable_value [consumable_and_assignable] [[F_MOVE]] : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[COUNT_ACCESS:%.*]] = begin_access [modify] [unknown] [[COUNT_PROJ]] : $*Int
// CHECK:  end_access [[COUNT_ACCESS]] : $*Int
// CHECK: } // end sil function '$s18callable_once_attr21testMixedCaptureKindsyyyyXEOonFyyXOofU_'
func testMixedCaptureKinds(_ f: @callable(once) () -> Void) {
  var count = 0
  let g = { @callable(once) in
    count += 1
    f()
  }
  g()
  _ = count
}

// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr17borrowedIsolationyScA_pSgyyYAXOoF : $@convention(thin) (@guaranteed @isolated(any) @callable(once) @callee_owned () -> ()) -> @owned Optional<any Actor> {
// CHECK: bb0({{%.*}} : @guaranteed $@isolated(any) @callable(once) @callee_owned () -> ()):
// CHECK:   function_extract_isolation {{%.*}} : $@isolated(any) @callable(once) @callee_owned () -> ()
// CHECK: } // end sil function '$s18callable_once_attr17borrowedIsolationyScA_pSgyyYAXOoF'
func borrowedIsolation(
  _ f: borrowing @escaping @isolated(any) @callable(once) () -> Void
) -> (any Actor)? {
  f.isolation
}

// The isolation of a consuming parameter is extracted from a borrow of its
// storage, not from a copy.
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr18consumingIsolationyScA_pSgyyYAXOonF : $@convention(thin) (@owned @isolated(any) @callable(once) @callee_owned () -> ()) -> @owned Optional<any Actor> {
// CHECK-NOT: load [copy]
// CHECK:   [[ACCESS:%.*]] = begin_access [read] [unknown]
// CHECK:   [[MARK:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[ACCESS]]
// CHECK-NOT: load [copy]
// CHECK:   [[FN:%.*]] = load_borrow [[MARK]]
// CHECK:   [[ISOLATION:%.*]] = function_extract_isolation [[FN]]
// CHECK:   copy_value [[ISOLATION]]
// CHECK:   end_borrow [[FN]]
// CHECK:   end_access [[ACCESS]]
// CHECK-NOT: load [copy]
// CHECK: } // end sil function '$s18callable_once_attr18consumingIsolationyScA_pSgyyYAXOonF'
func consumingIsolation(
  _ f: consuming @escaping @isolated(any) @callable(once) () -> Void
) -> (any Actor)? {
  f.isolation
}

func runAtMostOnce(_ body: @callable(once) () -> Void) { body() }

// A parameter or constant that holds a non-escaping noncopyable function is
// bound as a value rather than a box, and a closure that consumes it captures a
// copy, which the move checker turns into a move.
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr27testNonEscapingConstCaptureyyyyXEOonF : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK-NOT: alloc_box
// CHECK:  [[BODY_MOVE:%.*]] = move_value [lexical] {{%.*}} : $@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[BODY:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[BODY_MOVE]]
// CHECK:  [[BODY_BORROW:%.*]] = begin_borrow [[BODY]]
// CHECK:  [[BODY_COPY:%.*]] = copy_value [[BODY_BORROW]]
// CHECK:  [[COPY_MOVE:%.*]] = move_value [lexical] [var_decl] [[BODY_COPY]]
// CHECK:  [[COPY:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[COPY_MOVE]]
// CHECK:  [[CLOSURE_REF:%.*]] = function_ref @$s18callable_once_attr27testNonEscapingConstCaptureyyyyXEOonFyyXEOofU_
// CHECK:  [[CAPTURE:%.*]] = copy_value [[COPY]]
// CHECK:  partial_apply [called_at_most_once] [[CLOSURE_REF]]([[CAPTURE]]) : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> ()
// CHECK-NOT: alloc_box
// CHECK: } // end sil function '$s18callable_once_attr27testNonEscapingConstCaptureyyyyXEOonF'
func testNonEscapingConstCapture(_ body: @callable(once) () -> Void) {
  let copy = body
  runAtMostOnce { copy() }
}

func genericInout<T: ~Copyable>(_ x: inout T) {}

final class ClosureHolder {
  var f: (@callable(once) () -> Void)?
}

// A stored noncopyable function that's passed `inout` to a generic function is
// reabstracted in place. It's moved out of its storage, and the reabstracted
// result is moved back in when the generic function returns, within an opaque
// access that the move checker treats as a modification of the storage.
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr21testReabstractedInoutyyAA13ClosureHolderCF : $@convention(thin) (@guaranteed ClosureHolder) -> () {
// CHECK:  [[ACCESS:%.*]] = begin_access [modify] [dynamic] {{%.*}} : $*Optional<@callable(once) @callee_owned () -> ()>
// CHECK:  [[STORAGE:%.*]] = mark_unresolved_non_copyable_value [assignable_but_not_consumable] [[ACCESS]]
// CHECK:  [[OPAQUE:%.*]] = begin_access [modify] [static] [no_nested_conflict] [[STORAGE]]
// CHECK:  [[TEMP:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] {{%.*}} : $*Optional<@callable(once) @callee_owned @substituted <τ_0_0> () -> @out τ_0_0 for <()>>
// CHECK:  [[FN:%.*]] = load [take] [[OPAQUE]]
// CHECK:  switch_enum [[FN]]
// CHECK:  store {{%.*}} to [init] [[TEMP]]
// CHECK:  apply {{%.*}}<Optional<@callable(once) () -> ()>>([[TEMP]])
// CHECK:  [[RESULT:%.*]] = load [take] [[TEMP]]
// CHECK:  switch_enum [[RESULT]]
// CHECK:  store {{%.*}} to [init] [[OPAQUE]]
// CHECK-NEXT:  end_access [[OPAQUE]]
// CHECK-NEXT:  end_access [[ACCESS]]
// CHECK: } // end sil function '$s18callable_once_attr21testReabstractedInoutyyAA13ClosureHolderCF'
func testReabstractedInout(_ holder: ClosureHolder) {
  genericInout(&holder.f)
}

// A copyable function is still copied out of its storage and assigned over.
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr29testReabstractedCopyableInoutyyyyczF : $@convention(thin) (@inout @callee_guaranteed () -> ()) -> () {
// CHECK:  [[ACCESS:%.*]] = begin_access [modify] [unknown] %0
// CHECK-NOT: begin_access
// CHECK:  load [copy] [[ACCESS]]
// CHECK:  assign {{%.*}} to [[ACCESS]]
// CHECK-NEXT:  end_access [[ACCESS]]
// CHECK: } // end sil function '$s18callable_once_attr29testReabstractedCopyableInoutyyyyczF'
func testReabstractedCopyableInout(_ f: inout () -> Void) {
  genericInout(&f)
}
