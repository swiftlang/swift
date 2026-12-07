// RUN: %target-run-simple-swift(-enable-experimental-feature OnceFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature OnceFunctions -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_OnceFunctions

// A generic function that can trap before it calls an exactly-once closure,
// which another function forwards to it.

@inline(__always)
func callChecked<R>(_ x: Int, _ body: @once (Int) -> R) -> R {
  if x < 0 { fatalError() }
  return body(x)
}

func forward(_ x: Int, _ body: @once (Int) -> Int) -> Int {
  callChecked(x, body)
}

@inline(never)
func testForwardingToTrappingFunction(_ x: Int, _ y: Int) -> Int {
  forward(x) { $0 + y }
}

print("forwarding: \(testForwardingToTrappingFunction(41, 1))")
// CHECK: forwarding: 42

// An inlined throwing exactly-once closure, called with `try`, whose `catch`
// block has another predecessor.

struct Failure: Error {}

@inline(__always)
func callThrowing(_ body: @once () throws -> Int) throws -> Int {
  try body()
}

@inline(never)
func testInlinedThrowing(_ shouldThrow: Bool, _ tag: String) {
  do {
    let r = try callThrowing {
      if shouldThrow { throw Failure() }
      return tag.count
    }
    print("inlined throwing: \(r)")
  } catch {
    print("inlined throwing: caught")
  }
}

testInlinedThrowing(true, "a")
// CHECK-NEXT: inlined throwing: caught
testInlinedThrowing(false, "bc")
// CHECK-NEXT: inlined throwing: 2

// A function reference passed for an exactly-once parameter that's captured by
// another exactly-once closure.

@inline(__always)
func callInlined<R>(_ x: Int, _ body: @once (Int) -> R) -> R {
  body(x)
}

@inline(never)
func forwardToInlined<R>(_ x: Int, _ body: @once (Int) -> R) -> R {
  callInlined(x) { body($0) }
}

func increment(_ x: Int) -> Int { x + 1 }

@inline(never)
func testCapturedFunctionReference(_ x: Int) -> Int {
  forwardToInlined(x, increment)
}

print("captured function reference: \(testCapturedFunctionReference(41))")
// CHECK-NEXT: captured function reference: 42

// A plain closure converted to an exactly-once closure, which is called on one
// path and forwarded on another.

@inline(never)
func forwardNoninlined<R>(_ body: @once () -> R) -> R { body() }

@_optimize(none)
func callUnoptimized<R>(_ body: @once () -> R) -> R { body() }

@inline(__always)
func callOrForward<R>(_ direct: Bool, _ body: @once () -> R) -> R {
  if direct { return callUnoptimized(body) }
  return forwardNoninlined(body)
}

@inline(never)
func testCallOrForward(_ direct: Bool, _ body: () -> Int) -> Int {
  callOrForward(direct, body)
}

print("call or forward: \(testCallOrForward(true, { 1 })) \(testCallOrForward(false, { 2 }))")
// CHECK-NEXT: call or forward: 1 2

// Exactly-once closures with heap-allocated re-abstraction thunks, which are
// forwarded to a generic function.

@inline(__always)
func forwardToGeneric(_ body: @once () -> Int) -> Int {
  forwardNoninlined(body)
}

@inline(never)
func testForwardCapturingVar(_ y: Int) -> Int {
  var x = y
  let r = forwardToGeneric { x += 1; return x }
  return r + x
}

print("forward capturing var: \(testForwardCapturingVar(1))")
// CHECK-NEXT: forward capturing var: 4

@inline(never)
func forwardEscapingNoninlined<R>(_ body: @escaping @once () -> R) -> R { body() }

@inline(__always)
func forwardEscapingToGeneric(_ body: @escaping @once () -> Int) -> Int {
  forwardEscapingNoninlined(body)
}

final class Counter { var value = 1 }

@inline(never)
func testForwardEscaping(_ c: Counter) -> Int {
  forwardEscapingToGeneric { c.value }
}

print("forward escaping: \(testForwardEscaping(Counter()))")
// CHECK-NEXT: forward escaping: 1

// An inlined exactly-once closure that consumes a noncopyable capture and is
// called on either of two paths.

struct Resource: ~Copyable {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("Resource(\(tag)) deinit") }
}

@inline(never)
func useResource(_ r: consuming Resource) { print("Resource(\(r.tag)) used") }

@inline(__always)
func callOnEitherPath(_ first: Bool, _ body: @once () -> Void) {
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

testCalledOnEitherPath(true, "either first")
// CHECK-NEXT: first path
// CHECK-NEXT: Resource(either first) used
// CHECK-NEXT: Resource(either first) deinit
testCalledOnEitherPath(false, "either second")
// CHECK-NEXT: second path
// CHECK-NEXT: Resource(either second) used
// CHECK-NEXT: Resource(either second) deinit

// An exactly-once closure's context borrows a `borrowing` parameter that it
// captures, so the call doesn't destroy the parameter.

final class Tracker {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("Tracker(\(tag)) deinit") }
}

func callOnce(_ body: @once () -> Void) { body() }

@inline(never)
func testBorrowingParameterCapture(_ t: borrowing Tracker) {
  callOnce { print("Tracker(\(t.tag)) captured") }
  print("Tracker(\(t.tag)) still alive")
}

// CHECK-NEXT: Tracker(borrowing) captured
// CHECK-NEXT: Tracker(borrowing) still alive
// CHECK-NEXT: Tracker(borrowing) deinit
do {
  let t = Tracker("borrowing")
  testBorrowingParameterCapture(t)
}

// An exactly-once closure that consumes a Copyable capture consumes a copy of
// it, so the captured value lives until the end of its own scope.

@inline(never)
func sinkTracker(_ t: consuming Tracker) { print("Tracker(\(t.tag)) consumed") }

@inline(never)
func testConsumedCopyableCapture(_ tag: String, explicitly: Bool) {
  let t = Tracker(tag)
  if explicitly {
    callOnce { sinkTracker(consume t) }
  } else {
    callOnce { sinkTracker(t) }
  }
  print("Tracker(\(t.tag)) still alive")
}

// CHECK-NEXT: Tracker(implicit) consumed
// CHECK-NEXT: Tracker(implicit) still alive
// CHECK-NEXT: Tracker(implicit) deinit
testConsumedCopyableCapture("implicit", explicitly: false)
// CHECK-NEXT: Tracker(explicit) consumed
// CHECK-NEXT: Tracker(explicit) still alive
// CHECK-NEXT: Tracker(explicit) deinit
testConsumedCopyableCapture("explicit", explicitly: true)

// Exactly-once closures that are called by functions that aren't inlined.

@inline(never)
func call(_ f: @once () -> Void) {
  f()
  print("called")
}

@inline(never)
func callEscaping(_ f: @escaping @once () -> Void) {
  f()
  print("called")
}

@inline(never)
func hello() { print("hello") }

@inline(never)
func testCall(_ c: Counter) {
  call { c.value += 1 }
}

testCall(Counter())
// CHECK-NEXT: called

@inline(never)
func testCallConsuming(_ resource: consuming Resource) {
  call { _ = consume resource }
}

testCallConsuming(Resource("call"))
// CHECK-NEXT: Resource(call) deinit
// CHECK-NEXT: called

@inline(never)
func testCallEscaping(_ c: Counter) {
  callEscaping { c.value += 1 }
}

testCallEscaping(Counter())
// CHECK-NEXT: called

@inline(never)
func testCallGlobal() {
  callEscaping(hello)
}

testCallGlobal()
// CHECK-NEXT: hello
// CHECK-NEXT: called

@inline(never)
func testCallCaptureless() {
  call { print("body") }
}

testCallCaptureless()
// CHECK-NEXT: body
// CHECK-NEXT: called

// A stack-promoted closure doesn't own the noncopyable value that it borrows,
// so calling the closure must not destroy that value.
@inline(never)
func testCallBorrowing(_ resource: consuming Resource) {
  call { print(resource.tag) }
}

testCallBorrowing(Resource("borrowed"))
// CHECK-NEXT: borrowed
// CHECK-NEXT: called
// CHECK-NEXT: Resource(borrowed) deinit

// One capture is consumed by the call and the other is only borrowed, so only
// the first may be destroyed by the closure.
@inline(never)
func testCallMixed(
  _ consumed: consuming Resource, _ borrowed: consuming Resource
) {
  call {
    _ = consume consumed
    print(borrowed.tag)
  }
}

testCallMixed(Resource("mixed consumed"), Resource("mixed borrowed"))
// CHECK-NEXT: Resource(mixed consumed) deinit
// CHECK-NEXT: mixed borrowed
// CHECK-NEXT: called
// CHECK-NEXT: Resource(mixed borrowed) deinit

// One path calls the closure and the other forwards it, so the closure can't
// be deleted after the call is optimized into a direct call.

@_optimize(none)
func forwardUnoptimized(_ f: @once () -> Void) {
  f()
}

@inline(__always)
func callDirectlyOrForward(_ direct: Bool, _ f: @once () -> Void) {
  if direct {
    f()
  } else {
    forwardUnoptimized(f)
  }
  print("called")
}

@inline(never)
func testCallDirectlyOrForward(_ direct: Bool, _ resource: consuming Resource) {
  callDirectlyOrForward(direct) { _ = consume resource }
}

testCallDirectlyOrForward(true, Resource("direct"))
// CHECK-NEXT: Resource(direct) deinit
// CHECK-NEXT: called
testCallDirectlyOrForward(false, Resource("forwarded"))
// CHECK-NEXT: Resource(forwarded) deinit
// CHECK-NEXT: called

// A throwing exactly-once closure that consumes a capture and then throws must
// destroy the capture once and still count as called.

@inline(never)
func callThrowingNoninlined(_ f: @once () throws -> Void) throws {
  try f()
  print("called")
}

@inline(never)
func testCallThrowingConsuming(_ resource: consuming Resource) {
  do {
    try callThrowingNoninlined {
      _ = consume resource
      throw Failure()
    }
  } catch {
    print("caught")
  }
}

testCallThrowingConsuming(Resource("throwing"))
// CHECK-NEXT: Resource(throwing) deinit
// CHECK-NEXT: caught

// Exactly-once closures that capture generic noncopyable values.

struct Generic<T>: ~Copyable {
  var value: T
  let name: String
  deinit { print("Generic \(name) deinit") }
  consuming func use() { print("Generic \(name) used") }
  mutating func mutate() { print("Generic \(name) mutated") }
}

// The context owns an address-only capture, so the forwarder must move it out
// of the context instead of copying it.
@inline(never)
func testCallEscapingGeneric<T>(_ value: T, _ generic: consuming Generic<T>) {
  callEscaping { _ = consume generic }
}

testCallEscapingGeneric(1, Generic(value: 1, name: "escaping"))
// CHECK-NEXT: Generic escaping deinit
// CHECK-NEXT: called

// A generic noncopyable value is address-only, so a closure that consumes it
// captures it indirectly. The closure's context owns the value, which is
// destroyed exactly once, and a closure that mutates it captures it inout, so
// the caller keeps ownership.
@inline(never)
func testCallGenericConsuming<T>(_ value: T, _ generic: consuming Generic<T>) {
  call { generic.use() }
}

testCallGenericConsuming(1, Generic(value: 1, name: "consuming"))
// CHECK-NEXT: Generic consuming used
// CHECK-NEXT: Generic consuming deinit
// CHECK-NEXT: called

@inline(never)
func testCallGenericInout<T>(_ value: T) {
  var generic = Generic(value: value, name: "inout")
  call { generic.mutate() }
  generic.use()
}

testCallGenericInout(1)
// CHECK-NEXT: Generic inout mutated
// CHECK-NEXT: called
// CHECK-NEXT: Generic inout used
// CHECK-NEXT: Generic inout deinit

// A closure that consumes one generic noncopyable value and mutates another
// owns only the consumed value.
@inline(never)
func testCallGenericConsumingAndInout<T>(_ value: T) {
  let consumed = Generic(value: value, name: "consumed")
  var mutated = Generic(value: value, name: "mutated")
  call {
    consumed.use()
    mutated.mutate()
  }
  mutated.use()
}

testCallGenericConsumingAndInout(1)
// CHECK-NEXT: Generic consumed used
// CHECK-NEXT: Generic consumed deinit
// CHECK-NEXT: Generic mutated mutated
// CHECK-NEXT: called
// CHECK-NEXT: Generic mutated used
// CHECK-NEXT: Generic mutated deinit

// Exactly-once closures that are called by transparent functions.

@_transparent
func transparentCall(_ f: @once () -> Void) {
  f()
  print("called")
}

@_transparent
func transparentRebound(_ f: @once () -> Void) {
  let g = f
  g()
  print("called")
}

@_transparent
func transparentForwarded(_ f: @once () -> Void) {
  transparentRebound(f)
}

@inline(never)
func testTransparentCall(_ resource: consuming Resource) {
  transparentCall { _ = consume resource }
}

testTransparentCall(Resource("transparent"))
// CHECK-NEXT: Resource(transparent) deinit
// CHECK-NEXT: called

@inline(never)
func testTransparentRebound(_ resource: consuming Resource) {
  transparentRebound { _ = consume resource }
}

testTransparentRebound(Resource("transparent rebound"))
// CHECK-NEXT: Resource(transparent rebound) deinit
// CHECK-NEXT: called

@inline(never)
func testTransparentForwarded(_ resource: consuming Resource) {
  transparentForwarded { _ = consume resource }
}

testTransparentForwarded(Resource("transparent forwarded"))
// CHECK-NEXT: Resource(transparent forwarded) deinit
// CHECK-NEXT: called

// An exactly-once closure called through a re-abstraction thunk.

@inline(never)
func genericCall<R>(_ f: @once () -> R) -> R {
  let result = f()
  print("called")
  return result
}

@inline(never)
func makeGreeting() -> String { "greeting" }

@inline(never)
func testCallThroughThunk() {
  print(genericCall(makeGreeting))
}

testCallThroughThunk()
// CHECK-NEXT: called
// CHECK-NEXT: greeting

// Borrowing an exactly-once closure doesn't call it or drop it.

@inline(never)
func inspect(_ f: borrowing @once () -> Void) {
  print("inspected")
}

@inline(never)
func inspectEscaping(_ f: borrowing @escaping @once () -> Void) {
  print("inspected")
}

func withBody(_ body: () -> Void) { body() }

@inline(never)
func borrowAndCall(_ f: @once () -> Void) {
  inspect(f)
  inspect(f)
  f()
  print("called")
}

@inline(never)
func borrowInClosureAndCall(_ f: @once () -> Void) {
  withBody { inspect(f) }
  f()
  print("called")
}

@inline(never)
func testCallAfterBorrowing(_ resource: consuming Resource) {
  borrowAndCall { _ = consume resource }
}

testCallAfterBorrowing(Resource("after borrowing"))
// CHECK-NEXT: inspected
// CHECK-NEXT: inspected
// CHECK-NEXT: Resource(after borrowing) deinit
// CHECK-NEXT: called

@inline(never)
func testCallAfterClosureBorrowing(_ resource: consuming Resource) {
  borrowInClosureAndCall { _ = consume resource }
}

testCallAfterClosureBorrowing(Resource("after closure borrowing"))
// CHECK-NEXT: inspected
// CHECK-NEXT: Resource(after closure borrowing) deinit
// CHECK-NEXT: called

@inline(never)
func testCallLocalAfterBorrowing(_ resource: consuming Resource) {
  let f: @once () -> Void = { _ = consume resource }
  inspectEscaping(f)
  f()
  print("called")
}

testCallLocalAfterBorrowing(Resource("local after borrowing"))
// CHECK-NEXT: inspected
// CHECK-NEXT: Resource(local after borrowing) deinit
// CHECK-NEXT: called

print("done")
// CHECK-NEXT: done
