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

// An exactly-once closure that borrows a noncopyable local value doesn't
// destroy it.

@inline(never)
func testCallBorrowingLocal(_ tag: String) {
  let resource = Resource(tag)
  call { print("Resource(\(resource.tag)) borrowed") }
  print("Resource(\(resource.tag)) still alive")
}

testCallBorrowingLocal("borrowed local")
// CHECK-NEXT: Resource(borrowed local) borrowed
// CHECK-NEXT: called
// CHECK-NEXT: Resource(borrowed local) still alive
// CHECK-NEXT: Resource(borrowed local) deinit

// An exactly-once closure that borrows a `borrowing` noncopyable parameter is
// passed to a throwing function, which returns normally or throws after the
// call.

@inline(never)
func callOnceThenThrow(_ shouldThrow: Bool, _ body: @once () -> Void) throws {
  body()
  if shouldThrow { throw Failure() }
}

@inline(never)
func testThrowingCalleeBorrowingParameter(
  _ shouldThrow: Bool, _ resource: borrowing Resource
) {
  do {
    try callOnceThenThrow(shouldThrow) {
      print("Resource(\(resource.tag)) borrowed")
    }
    print("returned")
  } catch {
    print("caught")
  }
}

do {
  let resource = Resource("throwing callee")
  testThrowingCalleeBorrowingParameter(false, resource)
  testThrowingCalleeBorrowingParameter(true, resource)
}
// CHECK-NEXT: Resource(throwing callee) borrowed
// CHECK-NEXT: returned
// CHECK-NEXT: Resource(throwing callee) borrowed
// CHECK-NEXT: caught
// CHECK-NEXT: Resource(throwing callee) deinit

// An ordinary closure that borrows a `borrowing` exactly-once parameter
// doesn't call it or destroy it.

@inline(never)
func inspectInClosure(_ f: borrowing @once () -> Void) {
  withBody { inspect(f) }
}

@inline(never)
func inspectInClosureAndCall(_ f: @once () -> Void) {
  inspectInClosure(f)
  f()
  print("called")
}

@inline(never)
func testCallAfterBorrowedParameterInClosure(_ resource: consuming Resource) {
  inspectInClosureAndCall { _ = consume resource }
}

testCallAfterBorrowedParameterInClosure(Resource("borrowed parameter"))
// CHECK-NEXT: inspected
// CHECK-NEXT: Resource(borrowed parameter) deinit
// CHECK-NEXT: called

// Exactly-once closures that capture generic Copyable values. A closure that
// borrows such a value borrows the caller's copy, and a closure that consumes
// it consumes a copy of its own.

@inline(never)
func showValue<T>(_ value: borrowing T) { print("showing \(value)") }

@inline(never)
func sinkValue<T>(_ value: consuming T) { print("sinking \(value)") }

@inline(never)
func testGenericCopyableBorrowed<T>(_ make: () -> T) {
  let value = make()
  callOnce { showValue(value) }
  print("after")
}

@inline(never)
func testGenericCopyableConsumed<T>(_ make: () -> T) {
  let value = make()
  callOnce { sinkValue(value) }
  print("after")
}

final class Named: CustomStringConvertible {
  let name: String
  init(_ name: String) { self.name = name }
  deinit { print("Named(\(name)) deinit") }
  var description: String { name }
}

testGenericCopyableBorrowed { Named("generic borrowed") }
// CHECK-NEXT: showing generic borrowed
// CHECK-NEXT: after
// CHECK-NEXT: Named(generic borrowed) deinit
testGenericCopyableConsumed { Named("generic consumed") }
// CHECK-NEXT: sinking generic consumed
// CHECK-NEXT: after
// CHECK-NEXT: Named(generic consumed) deinit

// A capture list consumes a generic Copyable value into an exactly-once
// closure that must be re-abstracted, so the capture list's binding is
// destroyed before the closure is called. The closure keeps its own copy.

func withState<R>(_ body: @once (inout Int) throws -> R) throws -> R {
  var state = 0
  return try body(&state)
}

struct Wrapper<T> { var value: T }

@inline(never)
func testConsumedIntoCaptureList<T>(_ make: () -> T) {
  let wrapper = Wrapper(value: make())
  try? withState { [wrapper = consume wrapper] state in
    print("closure \(wrapper.value)")
    state += 1
  }
  print("after")
}

testConsumedIntoCaptureList { Named("capture list") }
// CHECK-NEXT: closure capture list
// CHECK-NEXT: Named(capture list) deinit
// CHECK-NEXT: after

// An exactly-once closure that's called on one path and forwarded to a
// function that isn't inlined on the other, so ClosureSpecialization must not specialize the forwarded call.
@inline(__always)
func callHereOrForward(_ here: Bool, _ f: @once () -> Void) {
  if here {
    f()
    print("called here")
  } else {
    call(f)
  }
}

@inline(never)
func testCallHereOrForward(_ here: Bool, _ resource: consuming Resource) {
  callHereOrForward(here) { _ = consume resource }
}

testCallHereOrForward(true, Resource("here"))
// CHECK-NEXT: Resource(here) deinit
// CHECK-NEXT: called here
testCallHereOrForward(false, Resource("there"))
// CHECK-NEXT: Resource(there) deinit
// CHECK-NEXT: called

// An escaping exactly-once closure that captures an exactly-once function
// reference.
@inline(__always)
func callInlinedEscaping<R>(_ x: Int, _ body: @escaping @once (Int) -> R) -> R {
  body(x)
}

@inline(never)
func forwardEscapingToInlined<R>(_ x: Int, _ body: @escaping @once (Int) -> R) -> R {
  callInlinedEscaping(x) { body($0) }
}

@inline(never)
func testEscapingCapturedFunctionReference(_ x: Int) -> Int {
  forwardEscapingToInlined(x, increment)
}

print("escaping captured function reference: \(testEscapingCapturedFunctionReference(41))")
// CHECK-NEXT: escaping captured function reference: 42

// A noncopyable constant captured by an exactly-once closure.
struct Pair: ~Copyable {
  var first: Int32
  var second: Int32
  deinit { print("Pair(\(first), \(second)) deinit") }
}

@inline(never)
func consumePair(_ p: consuming Pair) { print("Pair(\(p.first), \(p.second)) consumed") }

@inline(never)
func testConstantNoncopyableCapture() {
  let p = Pair(first: 1, second: 1)
  call { consumePair(p) }
}

testConstantNoncopyableCapture()
// CHECK-NEXT: Pair(1, 1) consumed
// CHECK-NEXT: Pair(1, 1) deinit
// CHECK-NEXT: called

@inline(never)
func testConstantNoncopyableEscapingCapture() {
  let p = Pair(first: 2, second: 2)
  callEscaping { consumePair(p) }
}

testConstantNoncopyableEscapingCapture()
// CHECK-NEXT: Pair(2, 2) consumed
// CHECK-NEXT: Pair(2, 2) deinit
// CHECK-NEXT: called

// The same constant, destroyed on another path.
@inline(never)
func testConstantNoncopyableCaptureOnOnePath(_ capture: Bool) {
  let p = Pair(first: 3, second: 3)
  if capture {
    callEscaping { consumePair(p) }
  }
  print("after")
}

testConstantNoncopyableCaptureOnOnePath(true)
// CHECK-NEXT: Pair(3, 3) consumed
// CHECK-NEXT: Pair(3, 3) deinit
// CHECK-NEXT: called
// CHECK-NEXT: after
testConstantNoncopyableCaptureOnOnePath(false)
// CHECK-NEXT: Pair(3, 3) deinit
// CHECK-NEXT: after

// An escaping exactly-once closure that's called on one path and forwarded on
// the other. Its call isn't combined, because the closure would then be
// destroyed without being called on the path that forwards it.

@inline(never)
func forwardEscapingOnce(_ f: @escaping @once () -> Void) { f() }

@inline(__always)
func callOrForwardEscapingOnce(_ direct: Bool, _ f: @escaping @once () -> Void) {
  if direct { f() } else { forwardEscapingOnce(f) }
}

@inline(never)
func testCallOrForwardEscapingOnce(_ direct: Bool, _ tag: String) {
  let t = Tracker(tag)
  callOrForwardEscapingOnce(direct) { print("using \(t.tag)") }
}

// CHECK-NEXT: using escaping direct
// CHECK-NEXT: Tracker(escaping direct) deinit
testCallOrForwardEscapingOnce(true, "escaping direct")
// CHECK-NEXT: using escaping forwarded
// CHECK-NEXT: Tracker(escaping forwarded) deinit
testCallOrForwardEscapingOnce(false, "escaping forwarded")

// A closure without captures passed for an escaping exactly-once parameter of
// an inlined function, which calls it directly.

@inline(never)
func answer() -> Int { 42 }

@inline(never)
func checkedAnswer(_ fail: Bool) throws -> Int {
  if fail { throw Failure() }
  return 42
}

@inline(__always)
func callEscapingInlined(_ f: @escaping @once () -> Int) -> Int { f() }

@inline(__always)
func tryEscapingInlined(
  _ fail: Bool, _ f: @escaping @once (Bool) throws -> Int
) throws -> Int {
  try f(fail)
}

@inline(never)
func testCallEscapingCaptureless() -> Int {
  callEscapingInlined { answer() }
}

@inline(never)
func testTryEscapingCaptureless(_ fail: Bool) {
  do {
    print("escaping captureless: \(try tryEscapingInlined(fail) { try checkedAnswer($0) })")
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

// A closure without captures passed for a throwing exactly-once parameter of a
// transparent function.

@_transparent
func transparentTry(
  _ fail: Bool, _ f: @once (Bool) throws -> Int
) throws -> Int {
  try f(fail)
}

@inline(never)
func testTransparentTryCaptureless(_ fail: Bool) {
  do {
    print("transparent try: \(try transparentTry(fail) { try checkedAnswer($0) })")
  } catch {
    print("transparent try: caught")
  }
}

// CHECK-NEXT: transparent try: 42
testTransparentTryCaptureless(false)
// CHECK-NEXT: transparent try: caught
testTransparentTryCaptureless(true)

// Exactly-once closures that capture generic noncopyable values and are called
// by a transparent function. The generic test functions aren't specialized, so
// the values stay address-only.

@_semantics("optimize.sil.specialize.generic.never")
@inline(never)
func testTransparentCallGenericConsuming<T>(_ value: T) {
  let generic = Generic(value: value, name: "transparent consuming")
  transparentCall { generic.use() }
}

// CHECK-NEXT: Generic transparent consuming used
// CHECK-NEXT: Generic transparent consuming deinit
// CHECK-NEXT: called
testTransparentCallGenericConsuming(1)

@_semantics("optimize.sil.specialize.generic.never")
@inline(never)
func testTransparentCallGenericInout<T>(_ value: T) {
  var generic = Generic(value: value, name: "transparent inout")
  transparentCall { generic.mutate() }
  generic.use()
}

// CHECK-NEXT: Generic transparent inout mutated
// CHECK-NEXT: called
// CHECK-NEXT: Generic transparent inout used
// CHECK-NEXT: Generic transparent inout deinit
testTransparentCallGenericInout(1)

@_semantics("optimize.sil.specialize.generic.never")
@inline(never)
func testTransparentCallGenericConsumingAndInout<T>(_ value: T) {
  let consumed = Generic(value: value, name: "transparent consumed")
  var mutated = Generic(value: value, name: "transparent mutated")
  transparentCall {
    consumed.use()
    mutated.mutate()
  }
  mutated.use()
}

// CHECK-NEXT: Generic transparent consumed used
// CHECK-NEXT: Generic transparent consumed deinit
// CHECK-NEXT: Generic transparent mutated mutated
// CHECK-NEXT: called
// CHECK-NEXT: Generic transparent mutated used
// CHECK-NEXT: Generic transparent mutated deinit
testTransparentCallGenericConsumingAndInout(1)

// A local exactly-once closure that is called directly.

@inline(never)
func testLocalCall(_ t: Tracker) {
  let f: @once () -> Void = { print("Tracker(\(t.tag)) used") }
  f()
}

// CHECK-NEXT: Tracker(local call) used
// CHECK-NEXT: Tracker(local call) deinit
testLocalCall(Tracker("local call"))

// A non-throwing exactly-once closure passed to an inlined rethrowing function
// from a function that can't throw.

@inline(__always)
func rethrowingCall(_ f: @once () throws -> Int) rethrows -> Int { try f() }

@inline(never)
func testRethrowingCaptureless() -> Int {
  rethrowingCall { 42 }
}

@inline(never)
func testRethrowingCapturing(_ tag: String) {
  let t = Tracker(tag)
  print("rethrowing: \(rethrowingCall { t.tag.count })")
}

// CHECK-NEXT: rethrowing: 42
print("rethrowing: \(testRethrowingCaptureless())")
// CHECK-NEXT: rethrowing: 9
// CHECK-NEXT: Tracker(rethrowed) deinit
testRethrowingCapturing("rethrowed")

// A local non-throwing exactly-once closure converted to a throwing type for an
// inlined rethrowing function.

@inline(never)
func testRethrowingConvertedCaptureless() -> Int {
  let f: @once () -> Int = { 42 }
  return rethrowingCall(f)
}

@inline(never)
func testRethrowingConvertedCapturing(_ tag: String) {
  let t = Tracker(tag)
  let f: @once () -> Int = { t.tag.count }
  print("rethrowing converted: \(rethrowingCall(f))")
}

// CHECK-NEXT: rethrowing converted: 42
print("rethrowing converted: \(testRethrowingConvertedCaptureless())")
// CHECK-NEXT: rethrowing converted: 9
// CHECK-NEXT: Tracker(converted) deinit
testRethrowingConvertedCapturing("converted")

// MandatoryInlining inlines the call of a transparent exactly-once autoclosure
// and deletes the closure.

@_transparent
func transparentEvaluate(_ body: @autoclosure @once () -> Void) {
  body()
}

@_transparent
func transparentEvaluateOrTrap(_ flag: Bool, _ body: @autoclosure @once () -> Void) {
  if flag {
    body()
    return
  }
  fatalError("not evaluated")
}

@inline(never)
func testInlinedAutoclosure(_ resource: consuming Resource) {
  transparentEvaluate(useResource(resource))
}

testInlinedAutoclosure(Resource("inlined autoclosure"))
// CHECK-NEXT: Resource(inlined autoclosure) used
// CHECK-NEXT: Resource(inlined autoclosure) deinit

// The path that doesn't call the closure is a dead end, which doesn't run the
// deinit of the closure's capture.
@inline(never)
func testInlinedAutoclosureOrTrap(_ flag: Bool, _ resource: consuming Resource) {
  transparentEvaluateOrTrap(flag, useResource(resource))
}

testInlinedAutoclosureOrTrap(true, Resource("inlined or trap"))
// CHECK-NEXT: Resource(inlined or trap) used
// CHECK-NEXT: Resource(inlined or trap) deinit

@inline(never)
func testInlinedAutoclosureGenericOrTrap<T>(_ flag: Bool, _ value: T) {
  let generic = Generic(value: value, name: "inlined or trap")
  transparentEvaluateOrTrap(flag, generic.use())
}

testInlinedAutoclosureGenericOrTrap(true, 1)
// CHECK-NEXT: Generic inlined or trap used
// CHECK-NEXT: Generic inlined or trap deinit

// An `@inline(always)` local function passed to a generic `@inline(always)`
// function. Both are inlined, along with the re-abstraction thunks that
// convert the function, and the closures are deleted.

@inline(always)
func callGenericAlwaysInlined<R>(_ f: @once () -> R) -> R { f() }

@inline(never)
func testAlwaysInlinedLocalFunction(_ tag: String) -> Int {
  let t = Tracker(tag)
  @inline(always) func count() -> Int { t.tag.count }
  return callGenericAlwaysInlined(count)
}

print("always inlined: \(testAlwaysInlinedLocalFunction("local"))")
// CHECK-NEXT: Tracker(local) deinit
// CHECK-NEXT: always inlined: 5

// Calls that consume on-stack contexts, which are allocated before another
// stack location that the call uses, so their deallocations must come after
// that location's.

@inline(never)
func makeLiteral<T: ExpressibleByIntegerLiteral>() -> T { 0 }

@inline(never)
func callOnceWithValue<T>(_ f: @once () -> Void, _ value: consuming T) {
  f()
}

@inline(never)
func callBothWithValue<T>(
  _ f: @once () -> Void, _ g: @callable(once) () -> Void, _ value: consuming T
) {
  f()
  g()
}

@inline(never)
func printValue(_ x: Int) { print("value \(x)") }

@inline(never)
func testConsumedContextNesting<T: ExpressibleByIntegerLiteral>(
  _ x: Int, _: T.Type
) -> Int {
  callOnceWithValue({ printValue(x) }, makeLiteral() as T)
  return x
}

@inline(never)
func testConsumedContextsNesting<T: ExpressibleByIntegerLiteral>(
  _ x: Int, _: T.Type
) -> Int {
  callBothWithValue({ printValue(x) }, { printValue(x + 1) }, makeLiteral() as T)
  return x
}

_ = testConsumedContextNesting(1, Int.self)
// CHECK-NEXT: value 1
_ = testConsumedContextsNesting(2, Int.self)
// CHECK-NEXT: value 2
// CHECK-NEXT: value 3

// An exactly-once closure that's forwarded to a function that isn't inlined,
// after a check that traps. ClosureSpecialization transfers the closure's
// noncopyable capture to the specialized call, so the path that traps
// destroys the capture instead of the closure.

@inline(__always)
func checkAndForward(_ fail: Bool, _ f: @once () -> Void) {
  if fail { fatalError("failed") }
  call(f)
}

@inline(never)
func testCheckAndForward(_ fail: Bool, _ resource: consuming Resource) {
  checkAndForward(fail) { _ = consume resource }
}

testCheckAndForward(false, Resource("check and forward"))
// CHECK-NEXT: Resource(check and forward) deinit
// CHECK-NEXT: called

// An exactly-once closure that the modify accessor of a generic subscript calls
// before it decides whether to use the result. The closure is wrapped in a
// re-abstraction thunk, whose call is combined once the accessor is inlined.

struct ExactlyOnceReplacingWrapper<Value> {
  var value: Value

  subscript(replacingIf condition: Bool, with newValue: @once () -> Value) -> Value {
    get {
      let replacement = newValue()
      return condition ? replacement : value
    }
    _modify {
      let replacement = newValue()
      if condition {
        value = replacement
      }
      yield &value
    }
  }
}

@inline(never)
func testModifyReplacingIf(_ condition: Bool, _ resource: consuming Resource) -> Int {
  var wrapper = ExactlyOnceReplacingWrapper(value: 1)
  wrapper[replacingIf: condition, with: { _ = consume resource; return 10 }] += 1
  return wrapper.value
}

print(testModifyReplacingIf(true, Resource("modify replaced")))
// CHECK-NEXT: Resource(modify replaced) deinit
// CHECK-NEXT: 11
print(testModifyReplacingIf(false, Resource("modify kept")))
// CHECK-NEXT: Resource(modify kept) deinit
// CHECK-NEXT: 2

print("done")
// CHECK-NEXT: done
