// RUN: %target-swift-frontend -emit-sil -enable-experimental-feature OnceFunctions -sil-verify-all %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -O -enable-experimental-feature OnceFunctions -sil-verify-all %s -o /dev/null

// REQUIRES: swift_feature_OnceFunctions

struct NC: ~Copyable {
  borrowing func test() {}
  consuming func take() {}
}

func calledAtMostOnce(_ fn: @callable(once) () -> Void) { fn() }
func calledAtMostOnceThrowing(_ fn: @callable(once) () -> Void) throws { fn() }

// CHECK-LABEL: sil hidden @$s42callable_once_attr_closure_stack_promotion4test3nc1yAA2NCV_tKF : $@convention(thin) (@guaranteed NC) -> @error any Error {
// CHECK: bb0([[NC:%.*]] : $NC):
// CHECK:  [[CLOSURE:%.*]] = function_ref @$s42callable_once_attr_closure_stack_promotion4test3nc1yAA2NCV_tKFyyXEOofU_
// CHECK:  [[PA:%.*]] = partial_apply [on_stack] [called_at_most_once] [[CLOSURE]]([[NC]]) : $@convention(thin) (@guaranteed NC) -> ()
// CHECK:  [[DEP:%.*]] = mark_dependence [[PA]] on [[NC]]
// CHECK:  [[CALLEE:%.*]] = function_ref @$s42callable_once_attr_closure_stack_promotion24calledAtMostOnceThrowingyyyyXEOonKF
// CHECK:  try_apply [[CALLEE]]([[DEP]]) : {{.*}}, normal [[NORMAL_BB:bb[0-9]+]], error [[ERROR_BB:bb[0-9]+]]
//
// CHECK: [[NORMAL_BB]]({{.*}}):
// CHECK-NEXT: dealloc_stack [[PA]]
//
// CHECK: [[ERROR_BB]]({{.*}}):
// CHECK-NEXT: dealloc_stack [[PA]]
// CHECK: } // end sil function '$s42callable_once_attr_closure_stack_promotion4test3nc1yAA2NCV_tKF'
func test(nc1: borrowing NC) throws {
  try calledAtMostOnceThrowing {
    nc1.test()
  }
}

// CHECK-LABEL: sil hidden @$s42callable_once_attr_closure_stack_promotion17testLocalVariableyyF : $@convention(thin) () -> () {
// CHECK: [[NC_STACK:%.*]] = alloc_stack [lexical] [var_decl] $NC, let, name "nc1"
// CHECK: [[NC:%.*]] = apply
// CHECK: [[CLOSURE:%.*]] = function_ref @$s42callable_once_attr_closure_stack_promotion17testLocalVariableyyFyyXEOofU_
// CHECK: [[PA:%.*]] = partial_apply [on_stack] [called_at_most_once] [[CLOSURE]]([[NC]]) : $@convention(thin) (@guaranteed NC) -> ()
// CHECK: [[DEP:%.*]] = mark_dependence [[PA]] on [[NC]]
// CHECK: [[CALLEE:%.*]] = function_ref @$s42callable_once_attr_closure_stack_promotion16calledAtMostOnceyyyyXEOonF
// CHECK: apply [[CALLEE]]([[DEP]])
// CHECK-NEXT: dealloc_stack [[PA]]
// CHECK: dealloc_stack [[NC_STACK]]
// CHECK: } // end sil function '$s42callable_once_attr_closure_stack_promotion17testLocalVariableyyF'
func testLocalVariable() {
  let nc1 = NC()
  calledAtMostOnce {
    nc1.test()
  }
}

// CHECK-LABEL: sil hidden @$s42callable_once_attr_closure_stack_promotion30testConsumingCaptureIsPromotedyyF : $@convention(thin) () -> () {
// CHECK: [[NC_STACK:%.*]] = alloc_stack [lexical] [var_decl] $NC, let, name "nc1"
// CHECK: [[CLOSURE:%.*]] = function_ref @$s42callable_once_attr_closure_stack_promotion30testConsumingCaptureIsPromotedyyFyyXEOofU_
// CHECK: [[NC:%.*]] = load [[NC_STACK]]
// CHECK: [[PA:%.*]] = partial_apply [on_stack] [called_at_most_once] [[CLOSURE]]([[NC]]) : $@convention(thin) (@owned NC) -> ()
// CHECK: [[CALLEE:%.*]] = function_ref @$s42callable_once_attr_closure_stack_promotion16calledAtMostOnceyyyyXEOonF
// CHECK: apply [[CALLEE]]([[PA]])
// CHECK-NEXT: dealloc_stack [[PA]]
// CHECK: dealloc_stack [[NC_STACK]]
// CHECK: } // end sil function '$s42callable_once_attr_closure_stack_promotion30testConsumingCaptureIsPromotedyyF'
func testConsumingCaptureIsPromoted() {
  let nc1 = NC()
  calledAtMostOnce {
    nc1.take()
  }
}

struct GenericNC<T>: ~Copyable {
  var t: T
  consuming func take() {}
  mutating func mutate() {}
}

// A noncopyable address-only value that the closure consumes is moved into the
// closure's on-stack context, which owns it, so nothing destroys the
// temporary after the call.
//
// CHECK-LABEL: sil hidden @$s42callable_once_attr_closure_stack_promotion27testGenericConsumingCaptureyyAA0H2NCVyxGnlF : $@convention(thin) <T> (@in GenericNC<T>) -> () {
// CHECK: [[TEMP:%.*]] = alloc_stack $GenericNC<T>
// CHECK: copy_addr [take] {{%.*}} to [init] [[TEMP]]
// CHECK: [[PA:%.*]] = partial_apply [on_stack] [called_at_most_once] {{%.*}}<T>([[TEMP]]) : $@convention(thin) <τ_0_0> (@in GenericNC<τ_0_0>) -> ()
// CHECK: [[DEP:%.*]] = mark_dependence [nonescaping] [[PA]] on [[TEMP]]
// CHECK: [[CALLEE:%.*]] = function_ref @$s42callable_once_attr_closure_stack_promotion16calledAtMostOnceyyyyXEOonF
// CHECK: apply [[CALLEE]]([[DEP]])
// CHECK-NEXT: dealloc_stack [[PA]]
// CHECK-NEXT: dealloc_stack [[TEMP]]
// CHECK: } // end sil function '$s42callable_once_attr_closure_stack_promotion27testGenericConsumingCaptureyyAA0H2NCVyxGnlF'
func testGenericConsumingCapture<T>(_ nc: consuming GenericNC<T>) {
  calledAtMostOnce {
    nc.take()
  }
}

// The closure's on-stack context owns the consumed value, but only holds the
// address of the value that it captures inout. Nothing destroys either value
// after the call.
//
// CHECK-LABEL: sil hidden @$s42callable_once_attr_closure_stack_promotion36testGenericConsumingAndInoutCapturesyyAA0H2NCVyxGn_AEztlF : $@convention(thin) <T> (@in GenericNC<T>, @inout GenericNC<T>) -> () {
// CHECK: bb0({{%.*}} : $*GenericNC<T>, [[OTHER:%.*]] : $*GenericNC<T>):
// CHECK: [[TEMP:%.*]] = alloc_stack $GenericNC<T>
// CHECK: copy_addr [take] {{%.*}} to [init] [[TEMP]]
// CHECK: [[PA:%.*]] = partial_apply [on_stack] [called_at_most_once] {{%.*}}<T>([[TEMP]], [[OTHER]]) : $@convention(thin) <τ_0_0> (@in GenericNC<τ_0_0>, @inout_aliasable GenericNC<τ_0_0>) -> ()
// CHECK: [[DEP1:%.*]] = mark_dependence [nonescaping] [[PA]] on [[TEMP]]
// CHECK: [[DEP2:%.*]] = mark_dependence [nonescaping] [[DEP1]] on [[OTHER]]
// CHECK: [[CALLEE:%.*]] = function_ref @$s42callable_once_attr_closure_stack_promotion16calledAtMostOnceyyyyXEOonF
// CHECK: apply [[CALLEE]]([[DEP2]])
// CHECK-NEXT: dealloc_stack [[PA]]
// CHECK-NEXT: dealloc_stack [[TEMP]]
// CHECK-NOT: destroy_addr
// CHECK: } // end sil function '$s42callable_once_attr_closure_stack_promotion36testGenericConsumingAndInoutCapturesyyAA0H2NCVyxGn_AEztlF'
func testGenericConsumingAndInoutCaptures<T>(_ nc: consuming GenericNC<T>, _ other: inout GenericNC<T>) {
  calledAtMostOnce {
    nc.take()
    other.mutate()
  }
}

@_transparent
func transparentAnd(
  _ lhs: Bool, _ rhs: @autoclosure @callable(once) () -> Bool
) -> Bool {
  lhs ? rhs() : false
}

final class Box {
  var value = 0
}

// Once inlined, the autoclosure is passed as a value rather than through the
// stack slot of the parameter, so its body is inlined too, on the one path that
// calls it.
// CHECK-LABEL: sil hidden @$s42callable_once_attr_closure_stack_promotion22testInlinedAutoclosureyS2b_AA3BoxCtF : $@convention(thin) (Bool, @guaranteed Box) -> Bool {
// CHECK-NOT: partial_apply
// CHECK-NOT: alloc_stack
// CHECK:   cond_br {{%.*}}, [[CALL:bb[0-9]+]], [[SKIP:bb[0-9]+]]
// CHECK: [[CALL]]:
// CHECK:   builtin "cmp_slt_Int{{32|64}}"
// CHECK: [[SKIP]]:
// CHECK-NOT: builtin "cmp_slt_Int{{32|64}}"
// CHECK: } // end sil function '$s42callable_once_attr_closure_stack_promotion22testInlinedAutoclosureyS2b_AA3BoxCtF'
func testInlinedAutoclosure(_ flag: Bool, _ box: Box) -> Bool {
  transparentAnd(flag, box.value > 0)
}

@_transparent
func transparentDiscard(_ fn: @callable(once) () -> Int) -> Int {
  _ = consume fn
  return 0
}

// Once inlined, the closure is destroyed without being called, so it's never
// formed at all.
// CHECK-LABEL: sil hidden @$s42callable_once_attr_closure_stack_promotion18testInlinedDiscardyS2iF : $@convention(thin) (Int) -> Int {
// CHECK-NOT: partial_apply
// CHECK-NOT: apply
// CHECK: } // end sil function '$s42callable_once_attr_closure_stack_promotion18testInlinedDiscardyS2iF'
func testInlinedDiscard(_ x: Int) -> Int {
  transparentDiscard { x }
}

// The on-stack context borrows a `borrowing` parameter that the closure
// doesn't consume, so the parameter isn't copied.
final class Klass {}
func use(_ k: Klass) {}

// CHECK-LABEL: sil hidden @$s42callable_once_attr_closure_stack_promotion28testBorrowingCopyableCaptureyyAA5KlassCF : $@convention(thin) (@guaranteed Klass) -> () {
// CHECK: bb0([[K:%.*]] : @noImplicitCopy $Klass):
// CHECK-NOT: strong_retain
// CHECK:   [[PA:%.*]] = partial_apply [on_stack] [called_at_most_once] {{%.*}}([[K]]) : $@convention(thin) (@guaranteed Klass) -> ()
// CHECK:   [[DEP:%.*]] = mark_dependence [[PA]] on [[K]]
// CHECK:   apply {{%.*}}([[DEP]])
// CHECK:   dealloc_stack [[PA]]
// CHECK-NOT: strong_release
// CHECK: } // end sil function '$s42callable_once_attr_closure_stack_promotion28testBorrowingCopyableCaptureyyAA5KlassCF'
func testBorrowingCopyableCapture(_ k: borrowing Klass) {
  calledAtMostOnce {
    use(k)
  }
}

// On a path that ends in an `unreachable`, passes like DeadObjectElimination
// can't tell where a closure's lifetime ends relative to the lifetimes of its
// borrowed captures if the closure is stored to memory. Once inlined, the
// closure that's passed to the parameter isn't.

@inline(never)
func report(_ message: String) -> Never {
  fatalError(message)
}

@_transparent
func fail(_ message: @autoclosure @callable(once) () -> String) -> Never {
  if Bool.random() {
    report(message())
  }
  fatalError()
}

// CHECK-LABEL: sil @$s42callable_once_attr_closure_stack_promotion10unexpectedyys5Error_pnF : $@convention(thin) (@owned any Error) -> () {
// CHECK-NOT:     alloc_stack {{.*}}@callable(once)
// CHECK:       } // end sil function '$s42callable_once_attr_closure_stack_promotion10unexpectedyys5Error_pnF'
public func unexpected(_ error: __owned any Error) {
  fail("unexpected error: \(String(reflecting: error))")
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-experimental-feature OnceFunctions -sil-verify-all %s > /dev/null
