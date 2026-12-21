// RUN: %target-run-simple-swift(-enable-experimental-feature OnceFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature OnceFunctions -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_OnceFunctions

struct Resource: ~Copyable {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("Resource(\(tag)) deinit") }
  consuming func use() { print("Resource(\(tag)) used") }
}

func identity<T>(_ f: @escaping (T) -> Void) -> (T) -> Void { f }

struct Payload {
  let tag: String
}

func consume(_ f: @callable(once) (Payload) -> Void, _ value: Payload) {
  f(value)
}

func consumeEscaping(_ f: @escaping @callable(once) (Payload) -> Void, _ value: Payload) {
  f(value)
}

func dontConsume(_ f: @callable(once) (Payload) -> Void) { /* never called */ }

func dontConsumeEscaping(_ f: @escaping @callable(once) (Payload) -> Void) { /* never called */ }

func makeClosure(_ tag: String) -> @callable(once) () -> Void {
  return { print("called \(tag)") }
}

func callIt(_ f: @callable(once) () -> Void) {
  f()
}

// An at-most-once closure invoked directly.
func testDirectCall() {
  let f = makeClosure("direct")
  f()
}

// CHECK: called direct
testDirectCall()

// Passing an at-most-once value through a parameter and calling it there.
func testPassThrough() {
  callIt(makeClosure("passthrough"))
}

// CHECK-NEXT: called passthrough
testPassThrough()

// An at-most-once value captured (moved) into another at-most-once
// closure at formation time, then invoked through the wrapper.
func testWrappedCapture() {
  let f = makeClosure("wrapped")
  let g = { @callable(once) in f() }
  g()
}

// CHECK-NEXT: called wrapped
testWrappedCapture()

// A captured `var` is moved into the closure at formation; reassigning the
// var afterward doesn't affect what the closure already captured, and the
// new value assigned to `f` is independently callable.
func testVarCaptureReassignedAfterFormation() {
  var f = makeClosure("original")
  let g = { @callable(once) in f() }
  f = makeClosure("reassigned")
  g()
  f()
}

// CHECK-NEXT: called original
// CHECK-NEXT: called reassigned
testVarCaptureReassignedAfterFormation()

// Nested at-most-once closures: the outer closure's capture (`inner`)
// itself captured `f` at its own formation time.
func testNestedClosures() {
  let f = makeClosure("nested")
  let inner = { @callable(once) in f() }
  let outer = { @callable(once) in inner() }
  outer()
}

// CHECK-NEXT: called nested
testNestedClosures()

// An at-most-once closure with a consuming capture that is never called
// must still destroy the capture when it goes out of scope.
func testConsumingCaptureNeverCalled() {
  let r = Resource("neverCalled")
  let g = { @callable(once) in r.use() }
  _ = g
}

// CHECK-NEXT: Resource(neverCalled) deinit
testConsumingCaptureNeverCalled()

// An at-most-once closure with a consuming capture that *is* called: the
// capture must be destroyed exactly once, by the use inside the closure body,
// not a second time when the closure's own context is torn down.
func testConsumingCaptureCalled() {
  let r = Resource("called")
  let g = { @callable(once) in r.use() }
  g()
}

// CHECK-NEXT: Resource(called) used
// CHECK-NEXT: Resource(called) deinit
testConsumingCaptureCalled()

// A closure mixing a consumed capture with a borrowed one: the borrowed
// capture must still be destroyed when the context is released, while the
// consumed one must be destroyed exactly once (by its use), not twice.
final class Tracker {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("Tracker(\(tag)) deinit") }
}

func testMixedConsumingAndBorrowingCaptures() {
  let r = Resource("mixed")
  let t = Tracker("mixed")
  let g = { @callable(once) in
    _ = t
    r.use()
  }
  g()
}

// CHECK-NEXT: Resource(mixed) used
// CHECK-NEXT: Resource(mixed) deinit
// CHECK-NEXT: Tracker(mixed) deinit
testMixedConsumingAndBorrowingCaptures()

// A closure's context borrows a `borrowing` parameter that it captures, so
// neither a call nor a drop of the closure destroys the parameter.
@inline(never)
func testBorrowingParameterCapture(_ t: borrowing Tracker, call: Bool) {
  if call {
    consume({ _ in print("Tracker(\(t.tag)) captured") }, Payload(tag: ""))
  } else {
    dontConsume { _ in print("Tracker(\(t.tag)) captured") }
  }
  print("Tracker(\(t.tag)) still alive")
}

// CHECK-NEXT: Tracker(borrowing) captured
// CHECK-NEXT: Tracker(borrowing) still alive
// CHECK-NEXT: Tracker(borrowing) still alive
// CHECK-NEXT: Tracker(borrowing) deinit
do {
  let t = Tracker("borrowing")
  testBorrowingParameterCapture(t, call: true)
  testBorrowingParameterCapture(t, call: false)
}

// A zero-sized `~Copyable` consuming capture must still be destroyed
// (regression test: an empty capture must not be dropped from the
// context's layout, since it would then never be destroyed at all).
struct EmptyResource: ~Copyable {
  deinit { print("EmptyResource deinit") }
  consuming func use() { print("EmptyResource used") }
}

func testEmptyConsumingCaptureCalled() {
  let r = EmptyResource()
  let g = { @callable(once) in r.use() }
  g()
}

// CHECK-NEXT: EmptyResource used
// CHECK-NEXT: EmptyResource deinit
testEmptyConsumingCaptureCalled()

func testEmptyConsumingCaptureNeverCalled() {
  let r = EmptyResource()
  let g = { @callable(once) in r.use() }
  _ = g
}

// CHECK-NEXT: EmptyResource deinit
testEmptyConsumingCaptureNeverCalled()

// The same scenarios via a parameter (not just a local `let`), exercising
// the at-most-once parameter binding path rather than closure formation.
func acceptsCalledAtMostOnce(_ f: @callable(once) () -> Void) { /* never called */ }

func testParameterNeverCalled() {
  let r = Resource("param")
  acceptsCalledAtMostOnce { r.use() }
}

// CHECK-NEXT: Resource(param) deinit
testParameterNeverCalled()

func acceptsAndCallsCalledAtMostOnce(_ f: @callable(once) () -> Void) {
  f()
}

func testParameterCalled() {
  let r = Resource("paramCalled")
  acceptsAndCallsCalledAtMostOnce { r.use() }
}

// CHECK-NEXT: Resource(paramCalled) used
// CHECK-NEXT: Resource(paramCalled) deinit
testParameterCalled()

// Test non-escaping at-most-once that is stack promoted.

struct BorrowableValue: ~Copyable {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("BorrowableValue(\(tag)) deinit") }
  borrowing func peek() { print("BorrowableValue(\(tag)) peek") }
}

func testStackPromotedClassCaptureCalled() {
  let t = Tracker("stackCalled")
  callIt { print("using \(t.tag)") }
}

// CHECK-NEXT: using stackCalled
// CHECK-NEXT: Tracker(stackCalled) deinit
testStackPromotedClassCaptureCalled()

func testStackPromotedClassCaptureNeverCalled() {
  let t = Tracker("stackNeverCalled")
  acceptsCalledAtMostOnce { print("using \(t.tag)") }
}

// CHECK-NEXT: Tracker(stackNeverCalled) deinit
testStackPromotedClassCaptureNeverCalled()

func testStackPromotedNoncopyableCaptureCalled() {
  let v = BorrowableValue("stackCalled")
  callIt { v.peek() }
}

// CHECK-NEXT: BorrowableValue(stackCalled) peek
// CHECK-NEXT: BorrowableValue(stackCalled) deinit
testStackPromotedNoncopyableCaptureCalled()

func testStackPromotedNoncopyableCaptureNeverCalled() {
  let v = BorrowableValue("stackNeverCalled")
  acceptsCalledAtMostOnce { v.peek() }
}

// CHECK-NEXT: BorrowableValue(stackNeverCalled) deinit
testStackPromotedNoncopyableCaptureNeverCalled()

// A stack-promoted closure that consumes one noncopyable capture and only
// borrows another one owns the first, but the enclosing function still owns the
// second, so calling or dropping the closure must not destroy it.

func testStackPromotedMixedNoncopyableCapturesCalled() {
  let r = Resource("mixedCalled")
  let v = BorrowableValue("mixedCalled")
  callIt {
    v.peek()
    r.use()
  }
}

// CHECK-NEXT: BorrowableValue(mixedCalled) peek
// CHECK-NEXT: Resource(mixedCalled) used
// CHECK-NEXT: Resource(mixedCalled) deinit
// CHECK-NEXT: BorrowableValue(mixedCalled) deinit
testStackPromotedMixedNoncopyableCapturesCalled()

func testStackPromotedMixedNoncopyableCapturesNeverCalled() {
  let r = Resource("mixedNeverCalled")
  let v = BorrowableValue("mixedNeverCalled")
  acceptsCalledAtMostOnce {
    v.peek()
    r.use()
  }
}

// CHECK-NEXT: Resource(mixedNeverCalled) deinit
// CHECK-NEXT: BorrowableValue(mixedNeverCalled) deinit
testStackPromotedMixedNoncopyableCapturesNeverCalled()

// Everything below duplicates the consuming-capture scenarios above for
// escaping at-most-once closures, to make sure escaping closures don't
// behave any differently from noescape ones.

func acceptsCalledAtMostOnceEscaping(_ f: @escaping @callable(once) () -> Void) { /* never called */ }

func acceptsAndCallsCalledAtMostOnceEscaping(_ f: @escaping @callable(once) () -> Void) {
  f()
}

func testConsumingCaptureCalledEscaping() {
  let r = Resource("calledEscaping")
  acceptsAndCallsCalledAtMostOnceEscaping { r.use() }
}

// CHECK-NEXT: Resource(calledEscaping) used
// CHECK-NEXT: Resource(calledEscaping) deinit
testConsumingCaptureCalledEscaping()

func testConsumingCaptureNeverCalledEscaping() {
  let r = Resource("neverCalledEscaping")
  acceptsCalledAtMostOnceEscaping { r.use() }
}

// CHECK-NEXT: Resource(neverCalledEscaping) deinit
testConsumingCaptureNeverCalledEscaping()

func testMixedConsumingAndBorrowingCapturesEscaping() {
  let r = Resource("mixedEscaping")
  let t = Tracker("mixedEscaping")
  acceptsAndCallsCalledAtMostOnceEscaping {
    _ = t
    r.use()
  }
}

// CHECK-NEXT: Resource(mixedEscaping) used
// CHECK-NEXT: Resource(mixedEscaping) deinit
// CHECK-NEXT: Tracker(mixedEscaping) deinit
testMixedConsumingAndBorrowingCapturesEscaping()

func testEmptyConsumingCaptureCalledEscaping() {
  let r = EmptyResource()
  acceptsAndCallsCalledAtMostOnceEscaping { r.use() }
}

// CHECK-NEXT: EmptyResource used
// CHECK-NEXT: EmptyResource deinit
testEmptyConsumingCaptureCalledEscaping()

func testEmptyConsumingCaptureNeverCalledEscaping() {
  let r = EmptyResource()
  acceptsCalledAtMostOnceEscaping { r.use() }
}

// CHECK-NEXT: EmptyResource deinit
testEmptyConsumingCaptureNeverCalledEscaping()

// Passing a concrete closure through a generic passthrough forces a
// representation-changing reabstraction thunk before the final
// `partial_apply [called_at_most_once]` can attach at-most-once semantics to
// the result.
func makeCalledAtMostOnce(_ f: @escaping (Payload) -> Void) -> @callable(once) (Payload) -> Void {
  return identity(f)
}

// A generic function's own body performs the escaping-to-at-most-once
// conversion directly on its abstract parameter, sharing one thunk across
// every instantiation of `T`.
func genericMakeCalledAtMostOnce<T>(_ f: @escaping (T) -> Void) -> @callable(once) (T) -> Void {
  return f
}

// A thunked conversion landing in an (implicitly noescape) at-most-once
// parameter still runs correctly.
func testCalledThroughThunk() {
  consume(makeCalledAtMostOnce { print("called \($0.tag)") }, Payload(tag: "direct"))
}

// CHECK: called direct
testCalledThroughThunk()

// The same conversion landing in an escaping at-most-once parameter.
func testCalledThroughThunkEscaping() {
  consumeEscaping(makeCalledAtMostOnce { print("called \($0.tag)") }, Payload(tag: "escaping"))
}

// CHECK-NEXT: called escaping
testCalledThroughThunkEscaping()

// Calling a generically-produced at-most-once closure at a concrete type
// forces a second thunk (bridging the concrete argument to the closure's
// abstract calling convention) at the call site itself.
func testGenericBodyConversion() {
  let f = genericMakeCalledAtMostOnce { (s: String) in print("generic called \(s)") }
  f("hello")
}

// CHECK-NEXT: generic called hello
testGenericBodyConversion()

// A capture carried through the thunked conversion is released exactly once
// when the closure is called.
func testCalledThroughThunkReleasesCapture() {
  let t = Tracker("used")
  let f = makeCalledAtMostOnce { (_: Payload) in
    print("using \(t.tag)")
  }
  consume(f, Payload(tag: "x"))
}

// CHECK-NEXT: using used
// CHECK-NEXT: Tracker(used) deinit
testCalledThroughThunkReleasesCapture()

// A capture carried through the thunked conversion is still released exactly
// once even when the closure is never called.
func testNeverCalledThroughThunkReleasesCapture() {
  let t = Tracker("unused")
  let f = makeCalledAtMostOnce { (_: Payload) in
    print("using \(t.tag)")
  }
  dontConsume(f)
}

// CHECK-NEXT: Tracker(unused) deinit
testNeverCalledThroughThunkReleasesCapture()

@inline(never)
func specializedCalledAtMostOnce(_ fn: @callable(once) () -> Void) {
  fn()
}

@inline(never)
func testClosureSpecializationConsumingCapture() {
  let r = Resource("specialized")
  specializedCalledAtMostOnce {
    r.use()
  }
}

// CHECK-NEXT: Resource(specialized) used
// CHECK-NEXT: Resource(specialized) deinit
testClosureSpecializationConsumingCapture()

// A generic noncopyable value is address-only, so a closure that consumes it
// captures it indirectly. The closure's context owns the value, which is
// destroyed exactly once, whether or not the closure is called and whether or
// not it escapes.
struct GenericResource<T>: ~Copyable {
  let value: T
  let tag: String
  init(_ value: T, _ tag: String) { self.value = value; self.tag = tag }
  deinit { print("GenericResource(\(tag)) deinit") }
  consuming func use() { print("GenericResource(\(tag)) used") }
  mutating func mutate() { print("GenericResource(\(tag)) mutated") }
}

@inline(never)
func testGenericConsumingCapture<T>(_ value: T) {
  let r = GenericResource(value, "called")
  callIt {
    r.use()
  }
}

// CHECK-NEXT: GenericResource(called) used
// CHECK-NEXT: GenericResource(called) deinit
testGenericConsumingCapture(1)

@inline(never)
func testGenericConsumingCaptureNeverCalled<T>(_ value: T) {
  let r = GenericResource(value, "unused")
  dontConsume { (_: Payload) in
    r.use()
  }
}

// CHECK-NEXT: GenericResource(unused) deinit
testGenericConsumingCaptureNeverCalled(1)

@inline(never)
func testGenericConsumingCaptureEscaping<T>(_ value: T) {
  let r = GenericResource(value, "escaping")
  consumeEscaping({ (_: Payload) in r.use() }, Payload(tag: "x"))
}

// CHECK-NEXT: GenericResource(escaping) used
// CHECK-NEXT: GenericResource(escaping) deinit
testGenericConsumingCaptureEscaping(1)

@inline(never)
func testGenericConsumingCaptureEscapingNeverCalled<T>(_ value: T) {
  let r = GenericResource(value, "escaping unused")
  dontConsumeEscaping { (_: Payload) in r.use() }
}

// CHECK-NEXT: GenericResource(escaping unused) deinit
testGenericConsumingCaptureEscapingNeverCalled(1)

// A closure that mutates a generic noncopyable value captures it inout, so the
// closure's context doesn't own the value. The caller still owns it, and
// destroys it exactly once, whether or not the closure is called.
@inline(never)
func mutateGenericInoutCapture<T>(_ r: inout GenericResource<T>) {
  callIt {
    r.mutate()
  }
}

@inline(never)
func testGenericInoutCapture<T>(_ value: T) {
  var r = GenericResource(value, "inout")
  mutateGenericInoutCapture(&r)
  r.use()
}

// CHECK-NEXT: GenericResource(inout) mutated
// CHECK-NEXT: GenericResource(inout) used
// CHECK-NEXT: GenericResource(inout) deinit
testGenericInoutCapture(1)

@inline(never)
func testGenericInoutCaptureNeverCalled<T>(_ value: T) {
  var r = GenericResource(value, "inout unused")
  dontConsume { (_: Payload) in
    r.mutate()
  }
  r.use()
}

// CHECK-NEXT: GenericResource(inout unused) used
// CHECK-NEXT: GenericResource(inout unused) deinit
testGenericInoutCaptureNeverCalled(1)

// A closure that consumes one generic noncopyable value and mutates another
// owns only the consumed value.
@inline(never)
func testGenericConsumingAndInoutCaptures<T>(_ value: T) {
  let consumed = GenericResource(value, "mixed consumed")
  var mutated = GenericResource(value, "mixed inout")
  callIt {
    consumed.use()
    mutated.mutate()
  }
  mutated.use()
}

// CHECK-NEXT: GenericResource(mixed consumed) used
// CHECK-NEXT: GenericResource(mixed consumed) deinit
// CHECK-NEXT: GenericResource(mixed inout) mutated
// CHECK-NEXT: GenericResource(mixed inout) used
// CHECK-NEXT: GenericResource(mixed inout) deinit
testGenericConsumingAndInoutCaptures(1)

@inline(never)
func testGenericConsumingAndInoutCapturesNeverCalled<T>(_ value: T) {
  let consumed = GenericResource(value, "mixed consumed unused")
  var mutated = GenericResource(value, "mixed inout unused")
  dontConsume { (_: Payload) in
    consumed.use()
    mutated.mutate()
  }
  mutated.use()
}

// CHECK-NEXT: GenericResource(mixed consumed unused) deinit
// CHECK-NEXT: GenericResource(mixed inout unused) used
// CHECK-NEXT: GenericResource(mixed inout unused) deinit
testGenericConsumingAndInoutCapturesNeverCalled(1)

@_transparent
func transparentAnd(
  _ lhs: Bool, _ rhs: @autoclosure @callable(once) () -> Bool
) -> Bool {
  lhs ? rhs() : false
}

func isPositive(_ t: Tracker, _ value: Int) -> Bool {
  print("checking \(t.tag)")
  return value > 0
}

func testInlinedAutoclosure(_ flag: Bool, _ tag: String) {
  let t = Tracker(tag)
  print(transparentAnd(flag, isPositive(t, 1)))
}

// CHECK-NEXT: checking inlined called
// CHECK-NEXT: true
// CHECK-NEXT: Tracker(inlined called) deinit
testInlinedAutoclosure(true, "inlined called")

// CHECK-NEXT: false
// CHECK-NEXT: Tracker(inlined never called) deinit
testInlinedAutoclosure(false, "inlined never called")

@_transparent
func transparentRebound(_ fn: @callable(once) () -> Void) {
  let g = fn
  g()
}

@_transparent
func transparentForwarded(_ fn: @callable(once) () -> Void) {
  transparentRebound(fn)
}

@_transparent
func transparentDiscard(_ fn: @callable(once) () -> Void) {
  _ = consume fn
}

func testInlinedRebinding() {
  let t = Tracker("rebound")
  transparentRebound { print("using \(t.tag)") }
}

// CHECK-NEXT: using rebound
// CHECK-NEXT: Tracker(rebound) deinit
testInlinedRebinding()

func testInlinedForwarding() {
  let t = Tracker("forwarded")
  transparentForwarded { print("using \(t.tag)") }
}

// CHECK-NEXT: using forwarded
// CHECK-NEXT: Tracker(forwarded) deinit
testInlinedForwarding()

func testInlinedDiscard() {
  let r = Resource("discarded")
  transparentDiscard { r.use() }
}

// CHECK-NEXT: Resource(discarded) deinit
testInlinedDiscard()

@_transparent
func andRethrowing(
  _ lhs: Bool, _ rhs: @autoclosure @callable(once) () throws -> Bool
) rethrows -> Bool {
  lhs ? try rhs() : false
}

@inline(never)
func testRethrowingAutoclosure(_ flag: Bool, _ x: Int) -> Bool {
  andRethrowing(flag, x > 0)
}

// CHECK-NEXT: true
// CHECK-NEXT: false
print(testRethrowingAutoclosure(true, 1))
print(testRethrowingAutoclosure(false, 1))

func genericCallAtMostOnce<R>(_ fn: @callable(once) () -> R) -> R { fn() }

func makeTag() -> String { "thunk" }

// CHECK-NEXT: thunk
print(genericCallAtMostOnce(makeTag))

struct Failure: Error {}

@inline(never)
func callThrowing(_ fn: @callable(once) () throws -> Void) throws {
  try fn()
}

func testThrowingCapture(_ tag: String) {
  let t = Tracker(tag)
  do {
    try callThrowing {
      print("throwing from \(t.tag)")
      throw Failure()
    }
  } catch {
    print("caught")
  }
}

// CHECK-NEXT: throwing from throwing capture
// CHECK-NEXT: caught
// CHECK-NEXT: Tracker(throwing capture) deinit
testThrowingCapture("throwing capture")

@inline(__always)
func callThrowingInlined(_ fn: @callable(once) () throws -> Int) throws -> Int {
  try fn()
}

@inline(never)
func testInlinedThrowingCapture(_ shouldThrow: Bool, _ tag: String) {
  let t = Tracker(tag)
  do {
    let r = try callThrowingInlined {
      if shouldThrow { throw Failure() }
      return t.tag.count
    }
    print("returned \(r)")
  } catch {
    print("caught")
  }
}

// CHECK-NEXT: caught
// CHECK-NEXT: Tracker(inlined throw) deinit
testInlinedThrowingCapture(true, "inlined throw")
// CHECK-NEXT: returned 14
// CHECK-NEXT: Tracker(inlined return) deinit
testInlinedThrowingCapture(false, "inlined return")

// A borrowed at-most-once value can be inspected, and its owner can drop it
// without a call.
func inspectAtMostOnce(_ fn: borrowing @escaping @callable(once) () -> Void) {
  print("inspected")
}

func runBody(_ body: () -> Void) { body() }

@inline(never)
func testDropAfterBorrowing(_ tag: String) {
  let r = Resource(tag)
  let fn: @callable(once) () -> Void = { r.use() }
  runBody { inspectAtMostOnce(fn) }
}

// CHECK-NEXT: inspected
// CHECK-NEXT: Resource(borrowed) deinit
testDropAfterBorrowing("borrowed")

// The type of a borrowed function value is its static type.
@inline(never)
func dynamicType(
  _ fn: borrowing @escaping @callable(once) () -> Void
) -> ObjectIdentifier {
  ObjectIdentifier(type(of: fn))
}

// CHECK-NEXT: type: true
// CHECK-NEXT: type is not plain: true
do {
  let fn: @callable(once) () -> Void = { }
  print("type: \(dynamicType(fn) == ObjectIdentifier((@callable(once) () -> Void).self))")
  print("type is not plain: \(dynamicType(fn) != ObjectIdentifier((() -> Void).self))")
}

// An at-most-once function has the layout of an ordinary function.
// CHECK-NEXT: layout: true
print("layout: \(MemoryLayout<@callable(once) () -> Void>.size == MemoryLayout<() -> Void>.size && MemoryLayout<@callable(once) () -> Void>.alignment == MemoryLayout<() -> Void>.alignment)")

// An at-most-once closure with a consumed noncopyable capture, which is
// forwarded to a generic function through a heap-allocated re-abstraction
// thunk.

@inline(never)
func runGeneric<R>(_ fn: @callable(once) () -> R) -> R { fn() }

@inline(__always)
func forwardToGeneric(_ fn: @callable(once) () -> Int) -> Int { runGeneric(fn) }

@inline(never)
func consumeResource(_ r: consuming Resource) -> Int { r.tag.count }

@inline(never)
func testForwardConsumedCapture(_ tag: String) -> Int {
  let r = Resource(tag)
  return forwardToGeneric { consumeResource(r) }
}

// CHECK-NEXT: Resource(forwarded) deinit
// CHECK-NEXT: forwarded consumed capture: 9
print("forwarded consumed capture: \(testForwardConsumedCapture("forwarded"))")

// An inlined at-most-once closure that consumes a noncopyable capture and is
// called on either of two paths.

@inline(never)
func useResource(_ r: consuming Resource) { r.use() }

@inline(__always)
func callOnEitherPath(_ first: Bool, _ body: @callable(once) () -> Void) {
  if first {
    print("first path")
    body()
  } else {
    print("second path")
    body()
  }
}

@inline(never)
func testCalledOnEitherPath(_ first: Bool, _ tag: String) {
  let r = Resource(tag)
  callOnEitherPath(first) { useResource(r) }
}

// CHECK-NEXT: first path
// CHECK-NEXT: Resource(either first) used
// CHECK-NEXT: Resource(either first) deinit
testCalledOnEitherPath(true, "either first")
// CHECK-NEXT: second path
// CHECK-NEXT: Resource(either second) used
// CHECK-NEXT: Resource(either second) deinit
testCalledOnEitherPath(false, "either second")

// A closure with no captures that is converted without actually deiniting and
// then passed as an at-most-once argument.

@inline(never)
func callAtMostOnce(_ f: @callable(once) () -> Void) { f() }

@inline(never)
func printWithoutActuallyDeiniting() { print("without actually deiniting") }

@inline(never)
func testWithoutActuallyDeinitingClosureWithoutCaptures() {
  let f: @once () -> Void = { printWithoutActuallyDeiniting() }
  withoutActuallyDeiniting(f) { g in callAtMostOnce(g) }
}

// CHECK-NEXT: without actually deiniting
testWithoutActuallyDeinitingClosureWithoutCaptures()

// An at-most-once closure that borrows a `borrowing` noncopyable parameter is
// passed to a throwing function, which returns normally or throws after the
// call.

@inline(never)
func callThenThrow(_ shouldThrow: Bool, _ fn: @callable(once) () -> Void) throws {
  fn()
  if shouldThrow { throw Failure() }
}

@inline(never)
func testThrowingCalleeBorrowingParameter(
  _ shouldThrow: Bool, _ v: borrowing BorrowableValue
) {
  do {
    try callThenThrow(shouldThrow) { v.peek() }
    print("returned")
  } catch {
    print("caught")
  }
}

do {
  let v = BorrowableValue("throwing callee")
  testThrowingCalleeBorrowingParameter(false, v)
  testThrowingCalleeBorrowingParameter(true, v)
}
// CHECK-NEXT: BorrowableValue(throwing callee) peek
// CHECK-NEXT: returned
// CHECK-NEXT: BorrowableValue(throwing callee) peek
// CHECK-NEXT: caught
// CHECK-NEXT: BorrowableValue(throwing callee) deinit

// An inlined autoclosure that's called only on a path that ends in an
// `unreachable`, and that captures an owned parameter.

@inline(never)
func report(_ message: String) -> Never {
  fatalError(message)
}

@_transparent
func check(_ condition: Bool, _ message: @autoclosure @callable(once) () -> String) {
  if !condition {
    report(message())
  }
}

@inline(never)
func testAutoclosureOnUnreachablePath(
  _ condition: Bool, _ error: __owned any Error
) {
  check(condition, "unexpected error: \(String(reflecting: error))")
  print("checked")
}

// CHECK-NEXT: checked
testAutoclosureOnUnreachablePath(true, Failure())

// An at-most-once closure that borrows a generic Copyable value borrows the
// caller's copy, whether or not the closure is called.

@inline(never)
func showValue<T>(_ value: borrowing T) { print("showing \(value)") }

@inline(never)
func testGenericCopyableCapture<T>(_ call: Bool, _ make: () -> T) {
  let value = make()
  if call {
    callIt { showValue(value) }
  } else {
    acceptsCalledAtMostOnce { showValue(value) }
  }
  print("after")
}

final class Named: CustomStringConvertible {
  let name: String
  init(_ name: String) { self.name = name }
  deinit { print("Named(\(name)) deinit") }
  var description: String { name }
}

testGenericCopyableCapture(true) { Named("generic called") }
// CHECK-NEXT: showing generic called
// CHECK-NEXT: after
// CHECK-NEXT: Named(generic called) deinit
testGenericCopyableCapture(false) { Named("generic never called") }
// CHECK-NEXT: after
// CHECK-NEXT: Named(generic never called) deinit

// An at-most-once closure that's forwarded to a function that isn't
// inlined on one path and dropped on the other.
@inline(__always)
func forwardOrDrop(_ forward: Bool, _ fn: @callable(once) () -> Void) {
  if forward { specializedCalledAtMostOnce(fn) }
}

@inline(never)
func testForwardOrDropCopyableCapture(_ forward: Bool, _ tag: String) {
  let t = Tracker(tag)
  forwardOrDrop(forward) { print("Tracker(\(t.tag)) used") }
}

// CHECK-NEXT: Tracker(forwarded) used
// CHECK-NEXT: Tracker(forwarded) deinit
testForwardOrDropCopyableCapture(true, "forwarded")
// CHECK-NEXT: Tracker(dropped) deinit
testForwardOrDropCopyableCapture(false, "dropped")

@inline(never)
func testForwardOrDropConsumedCapture(_ forward: Bool, _ tag: String) {
  let r = Resource(tag)
  forwardOrDrop(forward) { r.use() }
}

// CHECK-NEXT: Resource(forwarded) used
// CHECK-NEXT: Resource(forwarded) deinit
testForwardOrDropConsumedCapture(true, "forwarded")
// CHECK-NEXT: Resource(dropped) deinit
testForwardOrDropConsumedCapture(false, "dropped")

// An at-most-once closure that consumes a noncopyable constant.
struct Pair: ~Copyable {
  var first: Int32
  var second: Int32
  deinit { print("Pair(\(first), \(second)) deinit") }
}

@inline(never)
func consumePair(_ p: consuming Pair) { print("Pair(\(p.first), \(p.second)) consumed") }

@inline(never)
func testConstantNoncopyableCaptureCalled() {
  let p = Pair(first: 1, second: 1)
  specializedCalledAtMostOnce { consumePair(p) }
}

// CHECK-NEXT: Pair(1, 1) consumed
// CHECK-NEXT: Pair(1, 1) deinit
testConstantNoncopyableCaptureCalled()

@inline(never)
func dontCallEscaping(_ f: @escaping @callable(once) () -> Void) { /* never called */ }

@inline(never)
func testConstantNoncopyableEscapingCaptureNeverCalled() {
  let p = Pair(first: 3, second: 3)
  dontCallEscaping { consumePair(p) }
}

// CHECK-NEXT: Pair(3, 3) deinit
testConstantNoncopyableEscapingCaptureNeverCalled()


// A specialized at-most-once closure with borrowed Copyable and ~Copyable
// captures.
@inline(never)
func testSpecializedBorrowedCaptures(_ t: Tracker, _ v: borrowing BorrowableValue) {
  specializedCalledAtMostOnce {
    print("Tracker(\(t.tag)) used")
    v.peek()
  }
}

// CHECK-NEXT: Tracker(borrowed captures) used
// CHECK-NEXT: BorrowableValue(borrowed captures) peek
// CHECK-NEXT: Tracker(borrowed captures) deinit
// CHECK-NEXT: after borrowed captures
// CHECK-NEXT: BorrowableValue(borrowed captures) deinit
do {
  let v = BorrowableValue("borrowed captures")
  testSpecializedBorrowedCaptures(Tracker("borrowed captures"), v)
  print("after borrowed captures")
}

// A specialized escaping at-most-once closure with a Copyable capture.
@inline(never)
func specializedCalledAtMostOnceEscaping(_ fn: @escaping @callable(once) () -> Void) {
  fn()
}

@inline(never)
func testSpecializedEscapingCapture(_ tag: String) {
  let t = Tracker(tag)
  specializedCalledAtMostOnceEscaping { print("Tracker(\(t.tag)) used") }
}

// CHECK-NEXT: Tracker(escaping) used
// CHECK-NEXT: Tracker(escaping) deinit
testSpecializedEscapingCapture("escaping")

// An at-most-once closure that captures another closure, which is
// specialized in a second round.
@inline(never)
func applyInt(_ f: (Int) -> Int, _ x: Int) -> Int { f(x) }

@inline(never)
func testSpecializedNestedClosureCapture(_ t: Tracker, _ y: Int) {
  let inner: (Int) -> Int = { $0 + t.tag.count }
  specializedCalledAtMostOnce { print("nested: \(applyInt(inner, y))") }
}

// CHECK-NEXT: nested: 7
// CHECK-NEXT: Tracker(nested) deinit
testSpecializedNestedClosureCapture(Tracker("nested"), 1)

// The thunk that reabstracts `ifClass` captures a closure without a context.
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

@inline(never)
func asObjectIdentifier(_ value: Any) -> ObjectIdentifier? {
  return checkValue(value, ifClass: { ObjectIdentifier($0) }, otherwise: { nil })
}

// CHECK-NEXT: object identifier: true false
do {
  let t = Tracker("identified")
  print("object identifier: \(asObjectIdentifier(t) == ObjectIdentifier(t)) \(asObjectIdentifier(1) != nil)")
}
// CHECK-NEXT: Tracker(identified) deinit

// An inlined at-most-once closure that consumes a noncopyable capture and is
// called on one path and dropped on the other. The path that drops the closure
// destroys the capture.

@inline(__always)
func callIfInlined(_ flag: Bool, _ body: @callable(once) () -> Void) {
  if flag { body() }
}

@inline(never)
func useEmptyResource(_ r: consuming EmptyResource) { r.use() }

@inline(never)
func testCalledOrDropped(_ flag: Bool) {
  let r = EmptyResource()
  callIfInlined(flag) { useEmptyResource(r) }
}

// CHECK-NEXT: EmptyResource used
// CHECK-NEXT: EmptyResource deinit
testCalledOrDropped(true)
// CHECK-NEXT: EmptyResource deinit
testCalledOrDropped(false)

// An at-most-once closure that consumes a noncopyable capture and is called on
// one path and forwarded on the other, so the call can't take the capture from
// the closure.

@_optimize(none)
func forwardAtMostOnceUnoptimized(_ body: @callable(once) () -> Void) { body() }

@inline(__always)
func callOrForwardAtMostOnce(_ direct: Bool, _ body: @callable(once) () -> Void) {
  if direct { body() } else { forwardAtMostOnceUnoptimized(body) }
}

@inline(never)
func testCallOrForwardConsumed(_ direct: Bool, _ tag: String) {
  let r = Resource(tag)
  callOrForwardAtMostOnce(direct) { useResource(r) }
}

// CHECK-NEXT: Resource(call or forward direct) used
// CHECK-NEXT: Resource(call or forward direct) deinit
testCallOrForwardConsumed(true, "call or forward direct")
// CHECK-NEXT: Resource(call or forward forwarded) used
// CHECK-NEXT: Resource(call or forward forwarded) deinit
testCallOrForwardConsumed(false, "call or forward forwarded")

// The same, except that the other path calls the closure through an inlined
// generic function.

@inline(__always)
func runGenericInlined<R>(_ f: @callable(once) () -> R) -> R { f() }

@inline(__always)
func callDirectlyOrGenerically(_ direct: Bool, _ body: @callable(once) () -> Void) {
  if direct { body() } else { runGenericInlined(body) }
}

@inline(never)
func testCallDirectlyOrGenerically(_ direct: Bool, _ tag: String) {
  let r = Resource(tag)
  callDirectlyOrGenerically(direct) { useResource(r) }
}

// CHECK-NEXT: Resource(directly) used
// CHECK-NEXT: Resource(directly) deinit
testCallDirectlyOrGenerically(true, "directly")
// CHECK-NEXT: Resource(generically) used
// CHECK-NEXT: Resource(generically) deinit
testCallDirectlyOrGenerically(false, "generically")

// An escaping at-most-once closure that's called on one path and forwarded on
// the other. Destroying it doesn't trap, so its call is combined while the
// closure is kept for the other path.

@inline(never)
func forwardEscapingAtMostOnce(_ f: @escaping @callable(once) () -> Void) { f() }

@inline(__always)
func callOrForwardEscapingAtMostOnce(
  _ direct: Bool, _ f: @escaping @callable(once) () -> Void
) {
  if direct { f() } else { forwardEscapingAtMostOnce(f) }
}

@inline(never)
func testCallOrForwardEscapingAtMostOnce(_ direct: Bool, _ tag: String) {
  let t = Tracker(tag)
  callOrForwardEscapingAtMostOnce(direct) { print("using \(t.tag)") }
}

// CHECK-NEXT: using escaping direct
// CHECK-NEXT: Tracker(escaping direct) deinit
testCallOrForwardEscapingAtMostOnce(true, "escaping direct")
// CHECK-NEXT: using escaping forwarded
// CHECK-NEXT: Tracker(escaping forwarded) deinit
testCallOrForwardEscapingAtMostOnce(false, "escaping forwarded")

// An at-most-once closure forwarded to an inlined generic function that can
// trap before it calls the closure.

@inline(__always)
func callCheckedAtMostOnce<R>(_ x: Int, _ body: @callable(once) (Int) -> R) -> R {
  if x < 0 { fatalError() }
  return body(x)
}

func forwardChecked(_ x: Int, _ body: @callable(once) (Int) -> Int) -> Int {
  callCheckedAtMostOnce(x, body)
}

@inline(never)
func testForwardingToTrappingFunction(_ x: Int, _ tag: String) -> Int {
  let r = Resource(tag)
  return forwardChecked(x) { useResource(r); return $0 + 1 }
}

// CHECK-NEXT: Resource(trapping) used
// CHECK-NEXT: Resource(trapping) deinit
// CHECK-NEXT: forwarding to trapping function: 42
print("forwarding to trapping function: \(testForwardingToTrappingFunction(41, "trapping"))")

// A closure without captures passed for an escaping at-most-once parameter of
// an inlined function, which calls it directly.

@inline(never)
func answer() -> Int { 42 }

@inline(never)
func checkedAnswer(_ fail: Bool) throws -> Int {
  if fail { throw Failure() }
  return 42
}

@inline(__always)
func callEscapingAtMostOnceInlined(
  _ fn: @escaping @callable(once) () -> Int
) -> Int {
  fn()
}

@inline(__always)
func tryEscapingAtMostOnceInlined(
  _ fail: Bool, _ fn: @escaping @callable(once) (Bool) throws -> Int
) throws -> Int {
  try fn(fail)
}

@inline(never)
func testCallEscapingCaptureless() -> Int {
  callEscapingAtMostOnceInlined { answer() }
}

@inline(never)
func testTryEscapingCaptureless(_ fail: Bool) {
  do {
    print("escaping captureless: \(try tryEscapingAtMostOnceInlined(fail) { try checkedAnswer($0) })")
  } catch {
    print("escaping captureless: caught")
  }
}

// CHECK-NEXT: escaping captureless: 42
print("escaping captureless: \(testCallEscapingCaptureless())")
// CHECK-NEXT: escaping captureless: 42
testTryEscapingCaptureless(false)
// CHECK-NEXT: escaping captureless: caught
testTryEscapingCaptureless(true)

// At-most-once closures that are called by a transparent function.

@_transparent
func transparentCall(_ fn: @callable(once) () -> Void) {
  fn()
  print("called")
}

@inline(never)
func sinkTracker(_ t: consuming Tracker) { print("Tracker(\(t.tag)) consumed") }

// The closure consumes a copy of its Copyable capture and borrows its
// noncopyable capture, so its context owns only the copy.
@inline(never)
func testTransparentCallConsumingCopyable(_ t: Tracker) {
  let v = BorrowableValue(t.tag)
  transparentCall {
    v.peek()
    sinkTracker(t)
  }
  print("Tracker(\(t.tag)) still alive")
}

// CHECK-NEXT: BorrowableValue(transparent copyable) peek
// CHECK-NEXT: Tracker(transparent copyable) consumed
// CHECK-NEXT: called
// CHECK-NEXT: Tracker(transparent copyable) still alive
// CHECK-NEXT: BorrowableValue(transparent copyable) deinit
// CHECK-NEXT: Tracker(transparent copyable) deinit
testTransparentCallConsumingCopyable(Tracker("transparent copyable"))

@inline(never)
func testTransparentCallConsumingNoncopyable(_ tag: String) {
  let r = Resource(tag)
  transparentCall { r.use() }
}

// CHECK-NEXT: Resource(transparent noncopyable) used
// CHECK-NEXT: Resource(transparent noncopyable) deinit
// CHECK-NEXT: called
testTransparentCallConsumingNoncopyable("transparent noncopyable")

// A non-throwing at-most-once closure passed to an inlined rethrowing function
// from a function that can't throw, directly and after a conversion of a
// local closure.

@inline(__always)
func rethrowingCallAtMostOnce(
  _ fn: @callable(once) () throws -> Int
) rethrows -> Int {
  try fn()
}

@inline(never)
func testRethrowingCapturing(_ tag: String) {
  let t = Tracker(tag)
  print("rethrowing: \(rethrowingCallAtMostOnce { t.tag.count })")
}

@inline(never)
func testRethrowingConvertedCapturing(_ tag: String) {
  let t = Tracker(tag)
  let fn: @callable(once) () -> Int = { t.tag.count }
  print("rethrowing converted: \(rethrowingCallAtMostOnce(fn))")
}

// CHECK-NEXT: rethrowing: 6
// CHECK-NEXT: Tracker(direct) deinit
testRethrowingCapturing("direct")
// CHECK-NEXT: rethrowing converted: 9
// CHECK-NEXT: Tracker(converted) deinit
testRethrowingConvertedCapturing("converted")

// At-most-once closures that capture generic noncopyable values and are
// dropped by a transparent function. The generic test functions aren't
// specialized, so the values stay address-only.

@_semantics("optimize.sil.specialize.generic.never")
@inline(never)
func testTransparentDiscardGenericConsuming<T>(_ value: T) {
  let r = GenericResource(value, "discarded consuming")
  transparentDiscard { r.use() }
  print("discarded")
}

// CHECK-NEXT: GenericResource(discarded consuming) deinit
// CHECK-NEXT: discarded
testTransparentDiscardGenericConsuming(1)

@_semantics("optimize.sil.specialize.generic.never")
@inline(never)
func testTransparentDiscardGenericConsumingAndInout<T>(_ value: T) {
  let consumed = GenericResource(value, "discarded consumed")
  var mutated = GenericResource(value, "discarded inout")
  transparentDiscard {
    consumed.use()
    mutated.mutate()
  }
  mutated.use()
}

// CHECK-NEXT: GenericResource(discarded consumed) deinit
// CHECK-NEXT: GenericResource(discarded inout) used
// CHECK-NEXT: GenericResource(discarded inout) deinit
testTransparentDiscardGenericConsumingAndInout(1)

// MandatoryInlining inlines the call of a transparent at-most-once
// autoclosure and deletes the closure. The path that drops the closure
// destroys its consumed capture instead.

@inline(never)
func testInlinedAutoclosureConsumedCapture(_ flag: Bool, _ tag: String) -> Bool {
  let r = Resource(tag)
  return transparentAnd(flag, consumeResource(r) > 0)
}

// CHECK-NEXT: Resource(inlined consumed called) deinit
// CHECK-NEXT: true
print(testInlinedAutoclosureConsumedCapture(true, "inlined consumed called"))
// CHECK-NEXT: Resource(inlined consumed dropped) deinit
// CHECK-NEXT: false
print(testInlinedAutoclosureConsumedCapture(false, "inlined consumed dropped"))

// With a call on each of two paths, the closure can't be deleted after
// inlining one call, so neither call is inlined.

@_transparent
func transparentEvaluateOnEitherPath(
  _ first: Bool, _ rhs: @autoclosure @callable(once) () -> Bool
) -> Bool {
  if first { return rhs() }
  return !rhs()
}

@inline(never)
func testInlinedAutoclosureOnEitherPath(_ first: Bool, _ tag: String) -> Bool {
  let r = Resource(tag)
  return transparentEvaluateOnEitherPath(first, consumeResource(r) > 0)
}

// CHECK-NEXT: Resource(inlined either first) deinit
// CHECK-NEXT: true
print(testInlinedAutoclosureOnEitherPath(true, "inlined either first"))
// CHECK-NEXT: Resource(inlined either second) deinit
// CHECK-NEXT: false
print(testInlinedAutoclosureOnEitherPath(false, "inlined either second"))

// The context of the inlined autoclosure owns a noncopyable address-only
// capture.

@inline(never)
func useGenericResource<T>(_ r: consuming GenericResource<T>) -> Bool {
  r.use()
  return true
}

@inline(never)
func testInlinedAutoclosureGenericCapture<T>(
  _ flag: Bool, _ value: T, _ tag: String
) -> Bool {
  let r = GenericResource(value, tag)
  return transparentAnd(flag, useGenericResource(r))
}

// CHECK-NEXT: GenericResource(inlined generic called) used
// CHECK-NEXT: GenericResource(inlined generic called) deinit
// CHECK-NEXT: true
print(testInlinedAutoclosureGenericCapture(true, 1, "inlined generic called"))
// CHECK-NEXT: GenericResource(inlined generic dropped) deinit
// CHECK-NEXT: false
print(testInlinedAutoclosureGenericCapture(false, 1, "inlined generic dropped"))

// A `try_apply` that consumes an on-stack context, which is allocated before
// another stack location that the call uses.

@inline(never)
func makeLiteral<T: ExpressibleByIntegerLiteral>() -> T { 0 }

@inline(never)
func callAtMostOnceThrowing<T>(
  _ f: @callable(once) () -> Void, _ value: consuming T
) throws {
  f()
}

@inline(never)
func printValue(_ x: Int) { print("value \(x)") }

@inline(never)
func testConsumedContextNestingThrowing<T: ExpressibleByIntegerLiteral>(
  _ x: Int, _: T.Type
) -> Int {
  try! callAtMostOnceThrowing({ printValue(x) }, makeLiteral() as T)
  return x
}

// CHECK-NEXT: value 3
_ = testConsumedContextNestingThrowing(3, Int.self)

// An at-most-once closure that's forwarded to a function that isn't inlined,
// after a check that traps. ClosureSpecialization transfers the closure's
// noncopyable capture to the specialized call, so the path that traps
// destroys the capture instead of the closure.

@inline(__always)
func checkAndForward(_ fail: Bool, _ fn: @callable(once) () -> Void) {
  if fail { fatalError("failed") }
  specializedCalledAtMostOnce(fn)
}

@inline(never)
func testCheckAndForward(_ fail: Bool, _ tag: String) {
  let r = Resource(tag)
  checkAndForward(fail) { r.use() }
}

// CHECK-NEXT: Resource(check and forward) used
// CHECK-NEXT: Resource(check and forward) deinit
testCheckAndForward(false, "check and forward")

// An at-most-once closure that the modify accessor of a generic subscript calls
// on one path and drops on the other. The closure is wrapped in a
// re-abstraction thunk, whose call is combined once the accessor is inlined.

struct AtMostOnceReplacingWrapper<Value> {
  var value: Value

  subscript(replacingIf condition: Bool, with newValue: @callable(once) () -> Value) -> Value {
    get { value }
    _modify {
      if condition {
        value = newValue()
      }
      yield &value
    }
  }
}

@inline(never)
func testModifyReplacingIf(_ condition: Bool, _ tag: String) -> Int {
  var wrapper = AtMostOnceReplacingWrapper(value: 1)
  let r = Resource(tag)
  wrapper[replacingIf: condition, with: { r.use(); return 10 }] += 1
  return wrapper.value
}

// CHECK-NEXT: Resource(modify replaced) used
// CHECK-NEXT: Resource(modify replaced) deinit
// CHECK-NEXT: 11
print(testModifyReplacingIf(true, "modify replaced"))
// CHECK-NEXT: Resource(modify kept) deinit
// CHECK-NEXT: 2
print(testModifyReplacingIf(false, "modify kept"))

// A stored at-most-once function that's passed `inout` to a generic function
// is reabstracted in place. It's moved out of its storage, and whatever the
// generic function leaves behind is moved back in, without the function being
// copied or destroyed along the way.

final class Completion {
  var handler: (@callable(once) () -> Void)?

  func complete() {
    if let handler = handler.take() {
      handler()
    } else {
      print("no handler")
    }
  }
}

struct Promise: ~Copyable {
  var handler: (@callable(once) () -> Void)?

  mutating func fulfill() {
    if let handler = handler.take() {
      handler()
    } else {
      print("no handler")
    }
  }
}

@inline(never)
func leaveInPlace<T: ~Copyable>(_ value: inout T) {}

@inline(never)
func leaveInPlaceAndThrow<T: ~Copyable>(_ value: inout T) throws {
  throw Failure()
}

@inline(never)
func testTakeFromClassProperty(_ tag: String) {
  let completion = Completion()
  let r = Resource(tag)
  completion.handler = { r.use() }
  completion.complete()
  completion.complete()
}

// CHECK-NEXT: Resource(class property taken) used
// CHECK-NEXT: Resource(class property taken) deinit
// CHECK-NEXT: no handler
testTakeFromClassProperty("class property taken")

@inline(never)
func testLeaveInClassProperty(_ call: Bool, _ tag: String) {
  let completion = Completion()
  let r = Resource(tag)
  completion.handler = { r.use() }
  leaveInPlace(&completion.handler)
  leaveInPlace(&completion.handler)
  if call {
    completion.complete()
  }
}

// CHECK-NEXT: Resource(class property left) used
// CHECK-NEXT: Resource(class property left) deinit
testLeaveInClassProperty(true, "class property left")
// CHECK-NEXT: Resource(class property dropped) deinit
testLeaveInClassProperty(false, "class property dropped")

@inline(never)
func testThrowWhileInClassProperty(_ tag: String) {
  let completion = Completion()
  let r = Resource(tag)
  completion.handler = { r.use() }
  do {
    try leaveInPlaceAndThrow(&completion.handler)
  } catch {
    print("caught")
  }
  completion.complete()
}

// CHECK-NEXT: caught
// CHECK-NEXT: Resource(class property thrown) used
// CHECK-NEXT: Resource(class property thrown) deinit
testThrowWhileInClassProperty("class property thrown")

@inline(never)
func testSwapLocalWithClassProperty(_ first: String, _ second: String) {
  let completion = Completion()
  let r1 = Resource(first)
  let r2 = Resource(second)
  completion.handler = { r1.use() }
  var local: (@callable(once) () -> Void)? = { r2.use() }
  swap(&local, &completion.handler)
  completion.complete()
  if let local = local.take() {
    local()
  }
}

// CHECK-NEXT: Resource(swapped in) used
// CHECK-NEXT: Resource(swapped in) deinit
// CHECK-NEXT: Resource(swapped out) used
// CHECK-NEXT: Resource(swapped out) deinit
testSwapLocalWithClassProperty("swapped out", "swapped in")

@inline(never)
func testTakeFromField(_ tag: String) {
  let r = Resource(tag)
  var promise = Promise(handler: { r.use() })
  leaveInPlace(&promise.handler)
  promise.fulfill()
  promise.fulfill()
}

// CHECK-NEXT: Resource(field taken) used
// CHECK-NEXT: Resource(field taken) deinit
// CHECK-NEXT: no handler
testTakeFromField("field taken")

@inline(never)
func callAndReplace(_ f: inout @callable(once) () -> Void) {
  leaveInPlace(&f)
  f()
  f = { print("replacement called") }
  leaveInPlace(&f)
}

@inline(never)
func testInoutParameter(_ tag: String) {
  let r = Resource(tag)
  var f: @callable(once) () -> Void = { r.use() }
  callAndReplace(&f)
  f()
}

// CHECK-NEXT: Resource(inout parameter) used
// CHECK-NEXT: Resource(inout parameter) deinit
// CHECK-NEXT: replacement called
testInoutParameter("inout parameter")

print("done")
// CHECK-NEXT: done
