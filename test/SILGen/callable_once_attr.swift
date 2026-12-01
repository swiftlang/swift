// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-experimental-feature OnceFunctions %s | %FileCheck %s

// REQUIRES: swift_feature_OnceFunctions

func makeClosure() -> @callable(once) () -> Void {
  return {}
}

// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr18testCallAtMostOnceyyyyXEnF : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK: bb0([[F:%.*]] : @owned $@noescape @callable(once) @callee_owned () -> ()):
// CHECK:  [[LOCAL:%.*]] = alloc_box ${ let @callable(once) @callee_owned () -> () }, let, name "local"
// CHECK:  [[CLOSURE_REF:%.*]] = function_ref @$s18callable_once_attr18testCallAtMostOnceyyyyXEnFyyXOofU_ : $@convention(thin) () -> ()
// CHECK:  [[CLOSURE_CALLED_ONCE:%.*]] = thin_to_thick_function [[CLOSURE_REF]] : $@convention(thin) () -> () to $@callable(once) @callee_owned () -> ()
// CHECK: } // end sil function '$s18callable_once_attr18testCallAtMostOnceyyyyXEnF'
func testCallAtMostOnce(_ f: @callable(once) () -> Void) {
  let local: @callable(once) () -> Void = {}
  _ = local
}

func run() {
  // CHECK-LABEL: sil private [closure] [ossa] @$s18callable_once_attr3runyyFyyXEfU_ : $@convention(thin) () -> ()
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

// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr22testClosureWithCapture1fyyyXEn_tF : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK:  [[FN:%.*]] = alloc_box ${ let @noescape @callable(once) @callee_owned () -> () }, let, name "f", argno 1
// CHECK:  [[FN_PROJ:%.*]] = project_box [[FN]] : ${ let @noescape @callable(once) @callee_owned () -> () }
// CHECK:  [[G_PROJ:%.*]] = project_box {{.*}} : ${ let @callable(once) @callee_owned () -> () }, 0
// CHECK:  [[CLOSURE_REF:%.*]] = function_ref @$s18callable_once_attr22testClosureWithCapture1fyyyXEn_tFyyXOofU_ : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> ()
// CHECK:  [[FN_ADDR:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[FN_PROJ]] : $*@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[FN_VALUE:%.*]] = load [take] [[FN_ADDR]] : $*@noescape @callable(once) @callee_owned () -> ()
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
// CHECK: } // end sil function '$s18callable_once_attr22testClosureWithCapture1fyyyXEn_tF'

// Make sure that the closure uses `consumable_and_assignable` to access the capture.
// CHECK-LABEL: sil private [closure] [ossa] @$s18callable_once_attr22testClosureWithCapture1fyyyXEn_tFyyXOofU_ : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK: bb0([[F_CAPTURE:%.*]] : @closureCapture @owned $@noescape @callable(once) @callee_owned () -> ()):
// CHECK:  [[F_BOX:%.*]] = alloc_stack $@noescape @callable(once) @callee_owned () -> (), var, name "f"
// CHECK:  [[F_ADDR:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[F_BOX]] : $*@noescape @callable(once) @callee_owned () -> ()
// CHECK:  store [[F_CAPTURE:%.*]] to [init] [[F_ADDR]] : $*@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[F_ADDR_2:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[F_ADDR]] : $*@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[F_FAKE_COPY:%.*]] = load [copy] [[F_ADDR_2]] : $*@noescape @callable(once) @callee_owned () -> ()
// CHECK:  apply [[F_FAKE_COPY]]() : $@noescape @callable(once) @callee_owned () -> ()
// CHECK: } // end sil function '$s18callable_once_attr22testClosureWithCapture1fyyyXEn_tFyyXOofU_'
func testClosureWithCapture(f: @callable(once) () -> Void) {
  let g = { @callable(once) in f() }
  let x = g
  x()
}

// Captured `var`s go through the same "move at formation" path as `let`s:
// forming `g` takes `f`'s current value out via [consumable_and_assignable]
// + load [take]. Reassigning `f` afterward also uses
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
// CHECK:  [[F_TAKE_ADDR:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[F_PROJ]] : $*@callable(once) @callee_owned () -> ()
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
// is still moved out of its box via [consumable_and_assignable] + load [take]
// at the point the closure literal is formed.
//
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr21testMixedCaptureKindsyyyyXEnF : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK:  [[F_PROJ:%.*]] = project_box {{.*}} : ${ let @noescape @callable(once) @callee_owned () -> () }, 0
// CHECK:  [[COUNT_BOX:%.*]] = alloc_box ${ var Int }, var, name "count"
// CHECK:  [[COUNT_BORROW:%.*]] = begin_borrow [var_decl] [[COUNT_BOX]] : ${ var Int }
// CHECK:  [[COUNT_BOX_COPY:%.*]] = copy_value [[COUNT_BORROW]] : ${ var Int }
// CHECK:  [[F_TAKE_ADDR:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[F_PROJ]] : $*@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[F_VALUE:%.*]] = load [take] [[F_TAKE_ADDR]] : $*@noescape @callable(once) @callee_owned () -> ()
// CHECK:  partial_apply [called_at_most_once] {{.*}}([[COUNT_BOX_COPY]], [[F_VALUE]]) : $@convention(thin) (@guaranteed { var Int }, @owned @noescape @callable(once) @callee_owned () -> ()) -> ()
// CHECK: } // end sil function '$s18callable_once_attr21testMixedCaptureKindsyyyyXEnF'

// CHECK-LABEL: sil private [closure] [ossa] @$s18callable_once_attr21testMixedCaptureKindsyyyyXEnFyyXOofU_ : $@convention(thin) (@guaranteed { var Int }, @owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK: bb0([[COUNT_CAPTURE:%.*]] : @closureCapture @guaranteed ${ var Int }, [[F_CAPTURE:%.*]] : @closureCapture @owned $@noescape @callable(once) @callee_owned () -> ()):
// CHECK:  [[COUNT_PROJ:%.*]] = project_box [[COUNT_CAPTURE]] : ${ var Int }, 0
// CHECK:  [[F_STACK:%.*]] = alloc_stack $@noescape @callable(once) @callee_owned () -> (), var, name "f"
// CHECK:  [[F_INIT_ADDR:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[F_STACK]] : $*@noescape @callable(once) @callee_owned () -> ()
// CHECK:  store [[F_CAPTURE]] to [init] [[F_INIT_ADDR]] : $*@noescape @callable(once) @callee_owned () -> ()
// CHECK:  [[COUNT_ACCESS:%.*]] = begin_access [modify] [unknown] [[COUNT_PROJ]] : $*Int
// CHECK:  end_access [[COUNT_ACCESS]] : $*Int
// CHECK: } // end sil function '$s18callable_once_attr21testMixedCaptureKindsyyyyXEnFyyXOofU_'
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

func runAtMostOnce(_ body: @callable(once) () -> Void) { body() }

// A constant that holds a non-escaping at-most-once function is bound in an
// immutable box, and a closure consumes it by value.
// CHECK-LABEL: sil hidden [ossa] @$s18callable_once_attr27testNonEscapingConstCaptureyyyyXEnF : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> () {
// CHECK:  [[BODY_BOX:%.*]] = alloc_box ${ let @noescape @callable(once) @callee_owned () -> () }, let, name "body", argno 1
// CHECK:  [[BODY_PROJ:%.*]] = project_box [[BODY_BOX]]
// CHECK:  [[COPY_BOX:%.*]] = alloc_box ${ let @noescape @callable(once) @callee_owned () -> () }, let, name "copy"
// CHECK:  [[COPY_BORROW:%.*]] = begin_borrow [lexical] [var_decl] [[COPY_BOX]]
// CHECK:  [[COPY_PROJ:%.*]] = project_box [[COPY_BORROW]]
// CHECK:  [[BODY_ADDR:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[BODY_PROJ]]
// CHECK:  [[BODY:%.*]] = load [copy] [[BODY_ADDR]]
// CHECK:  store [[BODY]] to [init] [[COPY_PROJ]]
// CHECK:  [[CLOSURE_REF:%.*]] = function_ref @$s18callable_once_attr27testNonEscapingConstCaptureyyyyXEnFyyXEfU_
// CHECK:  [[COPY_ADDR:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[COPY_PROJ]]
// CHECK:  [[COPY:%.*]] = load [take] [[COPY_ADDR]]
// CHECK:  partial_apply [called_at_most_once] [[CLOSURE_REF]]([[COPY]]) : $@convention(thin) (@owned @noescape @callable(once) @callee_owned () -> ()) -> ()
// CHECK: } // end sil function '$s18callable_once_attr27testNonEscapingConstCaptureyyyyXEnF'
func testNonEscapingConstCapture(_ body: @callable(once) () -> Void) {
  let copy = body
  runAtMostOnce { copy() }
}
