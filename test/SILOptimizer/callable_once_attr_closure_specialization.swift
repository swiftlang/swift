// RUN: %target-swift-frontend -emit-sil -enable-experimental-feature OnceFunctions -O -Xllvm -sil-print-after=ClosureSpecialization %s -o /dev/null 2>&1 | %FileCheck %s

// REQUIRES: swift_feature_OnceFunctions

final class Tracker {
  var x: Int = 0
}

struct BorrowableValue: ~Copyable {
  var y: Int

  borrowing func peek() -> Int { y }
}

@_silgen_name("consumeResourceTag")
func consumeResourceTag(_ x: Int)

struct Resource: ~Copyable {
  var tag: Int
  deinit { consumeResourceTag(-1) }
  consuming func use() { consumeResourceTag(tag) }
}


@inline(never)
func applyInt(_ f: (Int) -> Int, _ x: Int) -> Int { f(x) }

@inline(never)
func callAtMostOnce(_ fn: @callable(once) () -> Void) { fn() }

@inline(never)
func callAtMostOnceEscaping(_ fn: @escaping @callable(once) () -> Void) { fn() }

// A single Copyable capture, which the on-stack context borrows
@inline(never)
func testLocalVariableClass(_ t: Tracker, _ y: Int) {
  callAtMostOnce {
    t.x += y
  }
}

// CHECK-LABEL: sil shared [noinline] [ossa] @{{.*}}callAtMostOnce{{.*}}testLocalVariableClass{{.*}} : $@convention(thin) (@guaranteed Tracker, Int) -> () {
// CHECK: bb0([[TRACKER:%.*]] : @guaranteed $Tracker, [[Y:%.*]] : $Int):
// CHECK: [[CLOSURE_IMPL:%.*]] = function_ref @{{.*}}testLocalVariableClass{{.*}} : $@convention(thin) (@guaranteed Tracker, Int) -> ()
// CHECK: apply [[CLOSURE_IMPL]]([[TRACKER]], [[Y]])
// CHECK-NOT: destroy_value
// CHECK: } // end sil function

// Borrowed Copyable and ~Copyable captures
@inline(never)
func testMixedCaptures(_ t: Tracker, _ v: borrowing BorrowableValue, _ delta: Int) {
  callAtMostOnce {
    t.x += v.peek() + delta
  }
}

// CHECK-LABEL: sil shared [noinline] [ossa] @{{.*}}callAtMostOnce{{.*}}testMixedCaptures{{.*}} : $@convention(thin) (@guaranteed Tracker, @guaranteed BorrowableValue, Int) -> () {
// CHECK: bb0([[TRACKER:%.*]] : @guaranteed $Tracker, [[V:%.*]] : @guaranteed $BorrowableValue, [[DELTA:%.*]] : $Int):
// CHECK: [[CLOSURE_IMPL:%.*]] = function_ref @{{.*}}testMixedCaptures{{.*}} : $@convention(thin) (@guaranteed Tracker, @guaranteed BorrowableValue, Int) -> ()
// CHECK: apply [[CLOSURE_IMPL]]([[TRACKER]], [[V]], [[DELTA]])
// CHECK-NOT: destroy_value
// CHECK: } // end sil function

@inline(never)
func testConsumingNoncopyableCapture(_ r: consuming Resource) {
  callAtMostOnce {
    r.use()
  }
}

// The call consumes the closure, so the combiner moves the consumed capture into
// a direct call and deletes the closure.
//
// CHECK-LABEL: sil shared [noinline] [ossa] @{{.*}}callAtMostOnce{{.*}}testConsumingNoncopyableCapture{{.*}} : $@convention(thin) (@owned Resource) -> () {
// CHECK: bb0([[R:%.*]] : @owned $Resource):
// CHECK: [[CLOSURE_IMPL:%.*]] = function_ref @{{.*}}testConsumingNoncopyableCapture{{.*}} : $@convention(thin) (@owned Resource) -> ()
// CHECK-NOT: partial_apply
// CHECK: apply [[CLOSURE_IMPL]]([[R]])
// CHECK-NOT: destroy_value
// CHECK: } // end sil function


@inline(never)
func testEscapingCapture(_ t: Tracker, _ y: Int) {
  callAtMostOnceEscaping {
    t.x += y
  }
}

// CHECK-LABEL: sil shared [noinline] [ossa] @{{.*}}callAtMostOnceEscaping{{.*}} : $@convention(thin) (@owned Tracker, Int) -> () {
// CHECK: bb0([[TRACKER:%.*]] : @owned $Tracker, [[Y:%.*]] : $Int):
// CHECK: [[CLOSURE_IMPL:%.*]] = function_ref @{{.*}} : $@convention(thin) (@guaranteed Tracker, Int) -> ()
// CHECK: apply [[CLOSURE_IMPL]]([[TRACKER]], [[Y]])
// CHECK: destroy_value [[TRACKER]]
// CHECK: }

@inline(never)
func testOnStackCallSite(_ t: Tracker, _ y: Int) {
  callAtMostOnce { t.x += y }
}

@inline(never)
func testOnStackCallSite2(_ t: Tracker, _ y: Int) {
  callAtMostOnce { t.x -= y }
}

@inline(never)
func testEscapingCallSite(_ t: Tracker, _ y: Int) {
  callAtMostOnceEscaping { t.x += y }
}

// Captured closure value triggers multiple rounds of specialization

@inline(never)
func testNestedClosureCapture(_ t: Tracker, _ y: Int) {
  let inner: (Int) -> Int = { $0 + t.x }
  callAtMostOnce {
    t.x = applyInt(inner, y)
  }
}

// CHECK-LABEL: sil shared [noinline] [ossa] @{{.*}}callAtMostOnce{{.*}} : $@convention(thin) (@guaranteed Tracker, @guaranteed @callee_guaranteed (Int) -> Int, Int) -> () {
// CHECK: bb0([[TRACKER:%.*]] : @guaranteed $Tracker, [[INNER:%.*]] : @guaranteed $@callee_guaranteed (Int) -> Int, [[Y:%.*]] : $Int):
// CHECK: [[CLOSURE_IMPL:%.*]] = function_ref @{{.*}} : $@convention(thin) (@guaranteed Tracker, @guaranteed @callee_guaranteed (Int) -> Int, Int) -> ()
// CHECK: apply [[CLOSURE_IMPL]]([[TRACKER]], [[INNER]], [[Y]])
// CHECK-NOT: destroy_value
// CHECK: } // end sil function

// Trigger specialization
public func run() {
  let t = Tracker()
  testLocalVariableClass(t, 42)

  let t2 = Tracker()
  let v = BorrowableValue(y: 10)
  testMixedCaptures(t2, v, 5)

  testConsumingNoncopyableCapture(Resource(tag: 1))

  let t3 = Tracker()
  testEscapingCapture(t3, 42)

  let t4 = Tracker()
  testOnStackCallSite(t4, 1)
  testOnStackCallSite2(t4, 2)
  let t5 = Tracker()
  testEscapingCallSite(t5, 3)

  let t6 = Tracker()
  testNestedClosureCapture(t6, 5)
}

// At -O, the thunk that reabstracts `ifClass` captures a closure without a
// context, which is move-only but has no ownership.
private func checkValue<T>(
  _ value: Any,
  ifClass: @callable(once) (AnyObject) -> T,
  otherwise: @callable(once) () -> T
) -> T {
  if type(of: value) is AnyObject.Type {
    return ifClass(value as AnyObject)
  }
  return otherwise()
}

public func asObjectIdentifier(_ value: Any) -> ObjectIdentifier? {
  return checkValue(value, ifClass: { ObjectIdentifier($0) }, otherwise: { nil })
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-experimental-feature OnceFunctions -O -Xllvm -sil-print-after=ClosureSpecialization %s -o /dev/null > /dev/null
