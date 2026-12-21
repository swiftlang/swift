// RUN: %target-swift-frontend %s \
// RUN: -emit-sil -target %target-swift-5.1-abi-triple \
// RUN: -enable-experimental-feature OnceFunctions \
// RUN: -sil-verify-all -verify

// REQUIRES: swift_feature_OnceFunctions

func makeClosure() -> @callable(once) () -> Void {
  return {}
}

func testNeverCalled(_ f: @callable(once) () -> Void) {
  // Ok (at-most-once has "at most" semantics
}

func testCallAtMostOnce(_ f: @callable(once) () -> Void) {
  f()
}

func testCalledInOneBranchOnly(cond: Bool, _ f: @callable(once) () -> Void) {
  if cond {
    f() // Ok (still "at most once")
  }
}

func testCalledInBothBranches(cond: Bool, _ f: @callable(once) () -> Void) {
  if cond {
    f()
  } else {
    f()
  }
}

func testLocal() {
  let f: @callable(once) () -> Void = makeClosure()
  f() // Ok
}

func testMoveThenCall(_ f: @callable(once) () -> Void) {
  let g = f
  g()
}

func testMoveThenCallConditional(cond: Bool, _ f: @callable(once) () -> Void) {
  let g = f
  // expected-error@-1 {{'g' called more than once}}

  g() // expected-note {{called here}}

  if cond {
    g() // expected-note {{called again here}}
  }
}

func testImmediateCallOnReturnValue() {
  makeClosure()() // Ok
}

func testDoubleCall(_ f: @callable(once) () -> Void) { // expected-error {{'f' called more than once}}
  f() // expected-note {{called here}}
  f() // expected-note {{called again here}}
}

func testCalledInLoop(_ f: @callable(once) () -> Void) { // expected-error {{'f' called in a loop}}
  for _ in 0..<10 {
    f() // expected-note {{called in loop here}}
  }
}

func testWrappedInLocalClosure(_ f: @escaping @callable(once) () -> Void) {
  let g = { @callable(once) [f] in f() }
  g() // Ok
}

func testWrappedInLocalClosureImplicitly(_ f: @escaping @callable(once) () -> Void) {
  let g = { @callable(once) in f() }
  g()
}

func testWrappedInLocalClosureAndReassigned1(_ f: @escaping @callable(once) () -> Void) {
  var g = { @callable(once) in f() }
  g()
  g = { }
  g()
}

func testWrappedInLocalClosureAndReassigned2(_ f: @escaping @callable(once) () -> Void) {
  let g = { @callable(once) in f() }
  f = { }
  g()
}

func testWrappedInLocalClosureAndReassigned3(_ f: @escaping @callable(once) () -> Void) {
  let g = { @callable(once) in f() }
  f = { }
  g()
  f()
}

func testWrappedInLocalClosureAndReassignedMultiConsume(_ f: @escaping @callable(once) () -> Void) { // expected-error {{'f' consumed more than once}}
  let g = { @callable(once) in f() } // expected-note {{consumed here}}
  f() // expected-note {{called again here; calling a '@callable(once)' function consumes it}}
  f = { }
  g() // Ok
  f() // Ok
}

func passThroughParam(fn: @callable(once) () -> Void) {
  testCallAtMostOnce(fn) // Ok
}

func passThroughEscapingParam(fn: @escaping @callable(once) () -> Void) {
  testCallAtMostOnce(fn) // Ok
}

func testCallAtMostOnceThenForward(_ f: @callable(once) () -> Void) { // expected-error {{'f' consumed more than once}}
  f() // expected-note {{called here; calling a '@callable(once)' function consumes it}}
  testCallAtMostOnce(f) // expected-note {{consumed again here}}
}

func passThroughClosureOptional(fn: consuming (@callable(once) () -> Void)?) {
  guard let fn else { return }
  fn()
}

func passThroughClosureOptionalAndUnwrap(fn: consuming (@callable(once) () -> Void)?) { // expected-error {{'fn' consumed more than once}}
  fn?() // expected-note {{called here; calling a '@callable(once)' function consumes it}}
  guard let fn else { return } // expected-note {{consumed again here}}
  _ = fn
}

func testEarlyReturnBeforeCall(cond: Bool, _ f: @escaping @callable(once) () -> Void) {
  if cond { return }
  f()
}

func passConditionalThroughParamThenCall(cond: Bool, fn: @callable(once) () -> Void) { // expected-error {{'fn' consumed more than once}}
  if cond {
    testCallAtMostOnce(fn) // expected-note {{consumed here}}
  }
  fn() // expected-note {{called again here; calling a '@callable(once)' function consumes it}}
}

func localCaptureThenCall() {
  let fn: @callable(once) () -> Void = { } // expected-error {{'fn' consumed more than once}}
  _ = { @callable(once) [fn] in testCallAtMostOnce(fn) } // expected-note {{consumed here}}
  fn() // expected-note {{called again here; calling a '@callable(once)' function consumes it}}

  let other: @callable(once) () -> Void = { } // expected-error {{'other' consumed more than once}}
  _ = { @callable(once) in testCallAtMostOnce(other) } // expected-note {{consumed here}}
  other() // expected-note {{called again here; calling a '@callable(once)' function consumes it}}
}

func captureInRegularClosure(
  f: @escaping @callable(once) () -> Void,
  g: @escaping @callable(once) () -> Void, // expected-error {{missing reinitialization of closure capture 'g' after consume}}
  optF: consuming (@callable(once) () -> Void)? = nil
) {
  _ = { [f] in f() } // expected-error {{non-'Copyable' 'f' cannot be consumed when captured by an escaping closure or borrowed by a non-'Escapable' type}}
                     // expected-note@-1 {{called here; calling a '@callable(once)' function consumes it}}
  _ = { g() } // expected-note {{called here; calling a '@callable(once)' function consumes it}}

  guard let optF else { return }
  _ = { @callable(once) in optF() } // Ok
}

func testTwoIndependentParams(_ f: @callable(once) () -> Void, _ g: @callable(once) () -> Void) {
  f()
  g()
}

func testTwoIndependentParamsOneDoubled(_ f: @callable(once) () -> Void, _ g: @callable(once) () -> Void) { // expected-error {{'g' called more than once}}
  f()
  g() // expected-note {{called here}}
  g() // expected-note {{called again here}}
}

func testSwitchEachCaseCallsAtMostOnce(_ x: Int, _ f: @callable(once) () -> Void) {
  switch x {
  case 0:
    f()
  default:
    f()
  }
}

// Capturing `f` into `a` consumes it right there; calling `f()` again directly
// afterward must be caught locally, without any interprocedural reasoning
// about what `a`'s body does with its capture.
func testParamCaptureThenCallDirectly(f: @escaping @callable(once) () -> Void) { // expected-error {{'f' consumed more than once}}
  let a = { @callable(once) in f() } // expected-note {{consumed here}}
  f() // expected-note {{called again here; calling a '@callable(once)' function consumes it}}
  a()
}

// Same value captured by two different at-most-once closures without an
// intervening reassignment - only the first capture may consume it.
func testCapturedByTwoClosures(_ f: @escaping @callable(once) () -> Void) { // expected-error {{'f' consumed more than once}}
  let a = { @callable(once) in f() } // expected-note {{consumed here}}
  let b = { @callable(once) in f() } // expected-note {{consumed again here}}
  a()
  b()
}

// ... but capturing into two closures along mutually exclusive paths is fine.
func testCapturedByTwoClosuresMutuallyExclusive(_ f: @escaping @callable(once) () -> Void, cond: Bool) {
  if cond {
    let a = { @callable(once) in f() }
    a()
  } else {
    let b = { @callable(once) in f() }
    b()
  }
}

// A closure capturing multiple independent at-most-once values may call
// each of them once.
func testClosureCapturesTwoIndependentValues(f: @escaping @callable(once) () -> Void, g: @escaping @callable(once) () -> Void) {
  let a = { @callable(once) in
    f()
    g()
  }
  a()
}

// The "at most once" checking still applies *inside* the closure body to its
// own captures.
func testClosureCapturesAndDoubleCallsOneOfThem(f: @escaping @callable(once) () -> Void, g: @callable(once) () -> Void) { // expected-error 2 {{'f' called more than once}}
  let a = { @callable(once) in
    f() // expected-note 2 {{called here}}
    f() // expected-note 2 {{called again here}}
  }
  a()
}

// An at-most-once value can also be captured alongside ordinary (copyable)
// values without disturbing their capture kind.
func testMixedCaptureKinds(_ f: @escaping @callable(once) () -> Void, x: Int) {
  let g = { @callable(once) in
    print(x)
    f()
  }
  g()
}

// Nesting: an outer at-most-once closure capturing an inner one that
// itself captures the original value.
func testNestedCalledAtMostOnceClosures(_ f: @escaping @callable(once) () -> Void) {
  let inner = { @callable(once) in f() }
  let outer = { @callable(once) in inner() }
  outer()
}

func testNestedCalledAtMostOnceClosuresDouble(_ f: @escaping @callable(once) () -> Void) {
  let inner = { @callable(once) in f() }
  let outer = { @callable(once) in inner() }
  // expected-error@-1 {{'outer' called more than once}}
  outer() // expected-note {{called here}}
  outer() // expected-note {{called again here}}
}

// Returning a closure that captures an at-most-once value: the capture is
// consumed where the closure literal is formed, not where it's later called.
func makeWrapper(_ f: @escaping @callable(once) () -> Void) -> @callable(once) () -> Void {
  return { @callable(once) in f() }
}

func testUseWrapper(_ f: @escaping @callable(once) () -> Void) {
  let w = makeWrapper(f)
  w()
}

// A captured `var` follows the same "consumed at formation" rule as a `let`;
// reassigning it afterward is ordinary reinitialization, and using the new
// value again later is fine.
func testVarCaptureReassignedAfterFormation(_ f: @escaping @callable(once) () -> Void) {
  var f = f
  let g = { @callable(once) in f() }
  f = makeClosure()
  g()
  f()
}

// Without the reassignment, using `f` again after it was captured is a
// double consumption, exactly as it would be for a `let`.
func testVarCaptureUsedAgainWithoutReassignment(_ f: @escaping @callable(once) () -> Void) {
  var f = f // expected-warning {{variable 'f' was never mutated; consider changing to 'let' constant}}
  // expected-error@-1 {{'f' consumed more than once}}
  let g = { @callable(once) in f() } // expected-note {{consumed here}}
  g()
  f() // expected-note {{called again here; calling a '@callable(once)' function consumes it}}
}

// Explicit capture-list renaming (`[g2 = f]`) goes through the same
// consuming-capture path as a plain `[f]` capture.
func testCaptureListRename(_ f: @escaping @callable(once) () -> Void) {
  let g = { @callable(once) [g2 = f] in g2() }
  g()
}

// Use at-most-once as a property type, the parameter is implicitly `consuming`.
do {
  struct S1: ~Copyable {
    let operation: @callable(once) () -> Void
    
    init(operation: @escaping @callable(once) () -> Void) {
      // okay; the parameter is implicitly 'consuming'
      self.operation = operation
    }
    
    consuming func call() {
      operation()
    }
  }

  struct S2: ~Copyable {
    let operation: @callable(once) () -> Void
    
    init(operation: @escaping @callable(once) () -> Void) {
      self.operation = operation
    }

    deinit { // expected-note {{deinitializer declared here}}
    }

    consuming func call() {
      operation() // expected-error {{cannot partially consume 'self' when it has a deinitializer}}
    }
  }
}

// Passing an `inout` value of at-most-once function type to a generic
// `inout T` parameter reabstracts the function in place. That doesn't consume
// it, wherever it's stored.
func genericInout<T: ~Copyable>(_ x: inout T) {}
func genericInoutOptional<T: ~Copyable>(_ x: inout T?) {}
func genericInoutThrowing<T: ~Copyable>(_ x: inout T) throws {}

func testGenericInout(_ f: inout @callable(once) () -> Void) {
  genericInout(&f)
}

func testGenericInoutOptional(_ f: inout (@callable(once) () -> Void)?) {
  genericInoutOptional(&f)
}

func testGenericInoutThrowing(_ f: inout @callable(once) () -> Void) throws {
  try genericInoutThrowing(&f)
}

func testOptionalTake(_ f: inout (@callable(once) () -> Void)?) {
  _ = f.take()
}

func testOptionalTakeFromLocal() {
  var f: (@callable(once) () -> Void)? = {}
  if let g = f.take() {
    g()
  }
}

func testOptionalTakeFromEscapingCapture() -> () -> Void {
  var f: (@callable(once) () -> Void)? = {}
  return {
    if let g = f.take() {
      g()
    }
  }
}

var globalClosure: (@callable(once) () -> Void)?

func testOptionalTakeFromGlobal() {
  _ = globalClosure.take()
}

final class ClosureHolder {
  var f: (@callable(once) () -> Void)?

  func take() {
    _ = f.take()
  }

  func exchange(_ other: inout (@callable(once) () -> Void)?) {
    swap(&f, &other)
  }

  func passThrowing() throws {
    try genericInoutThrowing(&f)
  }
}

struct ClosureField: ~Copyable {
  var f: (@callable(once) () -> Void)?

  mutating func take() {
    _ = f.take()
  }
}

struct ClosureFieldWithDeinit: ~Copyable {
  var f: (@callable(once) () -> Void)?

  mutating func take() {
    _ = f.take()
  }

  deinit {}
}

func testOptionalTakeFromField(_ c: inout ClosureField) {
  _ = c.f.take()
}

// The function still has to be there to be passed `inout`.
func testGenericInoutAfterCall(_ f: inout @callable(once) () -> Void) { // expected-error {{'f' used after consume}}
  f() // expected-note {{called here; calling a '@callable(once)' function consumes it}}
  genericInout(&f) // expected-note {{used here}}
}

func testCallAfterGenericInout(_ f: inout @callable(once) () -> Void) {
  genericInout(&f)
  f()
  f = {}
}

// A function that's stored at the most general abstraction level is
// reabstracted the other way to be passed to a concrete `inout` parameter.
struct GenericField<T: ~Copyable>: ~Copyable {
  var value: T
}

func concreteInout(_ f: inout @callable(once) () -> Void) {}

func testConcreteInoutOfGenericField(
  _ s: inout GenericField<@callable(once) () -> Void>
) {
  concreteInout(&s.value)
  genericInout(&s.value)
}

// A function that isn't optional can't be called while it's in a global or in
// an escaping capture, but it can still be passed `inout`.
var globalFunction: @callable(once) () -> Void = {}

func testGenericInoutOfGlobal() {
  genericInout(&globalFunction)
}

func testGenericInoutOfEscapingCapture() -> () -> Void {
  var f: @callable(once) () -> Void = {}
  return { genericInout(&f) }
}

func testGenericInoutOfNonEscapingCapture() {
  var f: @callable(once) () -> Void = {}
  run { genericInout(&f) }
  f()
}

// The function isn't moved back into its storage on a path that never returns.
func genericInoutNever<T: ~Copyable>(_ x: inout T) -> Never { fatalError() }

func testGenericInoutNever(_ f: inout @callable(once) () -> Void) -> Never {
  genericInoutNever(&f) // expected-warning {{will never be executed}} expected-note {{a call to a never-returning function}}
}

func testGenericInoutNever(_ holder: ClosureHolder) -> Never {
  genericInoutNever(&holder.f) // expected-warning {{will never be executed}} expected-note {{a call to a never-returning function}}
}

// Reabstracting a function in place doesn't hide another access to its storage
// that overlaps with the `inout` access.
func borrowAndGenericInout<T: ~Copyable>(
  _ f: borrowing @escaping @callable(once) () -> Void, _ x: inout T
) {}
func genericInoutAndBorrow<T: ~Copyable>(
  _ x: inout T, _ f: borrowing @escaping @callable(once) () -> Void
) {}
func borrowOptionalAndGenericInout<T: ~Copyable>(
  _ f: borrowing (@callable(once) () -> Void)?, _ x: inout T
) {}
func genericInouts<T: ~Copyable>(_ x: inout T, _ y: inout T) {}

func testBorrowAndInout(_ f: inout @callable(once) () -> Void) {
  borrowAndGenericInout(f, &f) // expected-error {{overlapping accesses to 'f', but modification requires exclusive access}} expected-note {{conflicting access is here}}
}

func testInoutAndBorrow(_ f: inout @callable(once) () -> Void) {
  genericInoutAndBorrow(&f, f) // expected-error {{overlapping accesses to 'f', but modification requires exclusive access}} expected-note {{conflicting access is here}}
}

func testInoutAndInout(_ f: inout @callable(once) () -> Void) {
  genericInouts(&f, &f) // expected-error {{overlapping accesses to 'f', but modification requires exclusive access}} expected-note {{conflicting access is here}}
}

func testBorrowAndInoutOfLocal() {
  var f: (@callable(once) () -> Void)? = {}
  borrowOptionalAndGenericInout(f, &f) // expected-error {{overlapping accesses to 'f', but modification requires exclusive access}} expected-note {{conflicting access is here}}
}

func testBorrowAndInoutOfProperty(_ holder: ClosureHolder) {
  borrowOptionalAndGenericInout(holder.f, &holder.f) // expected-error {{overlapping accesses to 'f', but modification requires exclusive access}} expected-note {{conflicting access is here}}
}

// Passing a stored function to a non-escaping `borrowing` parameter converts a
// copy of it instead of borrowing its storage, so the move checker diagnoses
// the overlap.
func nonEscapingBorrowAndGenericInout<T: ~Copyable>(
  _ f: borrowing @callable(once) () -> Void, _ x: inout T
) {}

func testNonEscapingBorrowAndInout(_ f: inout @callable(once) () -> Void) { // expected-error {{'f' used after consume}}
  nonEscapingBorrowAndGenericInout(f, &f) // expected-note {{consumed here}} expected-note {{used here}}
}

// MARK: - rethrows

struct RethrowsError: Error {}

func rethrowsCallAtMostOnce<R>(
  _ body: @callable(once) () throws -> R
) rethrows -> R? {
  Bool.random() ? try body() : nil
}

func rethrowsForwardAtMostOnce<R>(
  _ body: @callable(once) () throws -> R
) rethrows -> R? {
  try rethrowsCallAtMostOnce(body)
}

func rethrowsCallOptionalAtMostOnce(
  _ body: consuming (@callable(once) () throws -> Void)?
) rethrows {
  try body?()
}

func callRethrowsAtMostOnce() throws {
  _ = rethrowsCallAtMostOnce { 1 }
  _ = rethrowsForwardAtMostOnce { 1 }
  rethrowsCallOptionalAtMostOnce(nil)
  rethrowsCallOptionalAtMostOnce { }
  _ = try rethrowsForwardAtMostOnce { () throws -> Int in throw RethrowsError() }
}

// A stored at-most-once function of a borrowed value can't be called, because
// calling it consumes it.

struct Callbacks: ~Copyable {
  var onDone: @callable(once) () -> Void

  func finish() {
    // expected-error@-1 {{'self' is borrowed and cannot be consumed}}
    onDone() // expected-note {{called here; calling a '@callable(once)' function consumes it}}
  }
}

func testCallStoredFunction(_ c: borrowing Callbacks) {
  // expected-error@-1 {{'c' is borrowed and cannot be consumed}}
  c.onDone() // expected-note {{called here; calling a '@callable(once)' function consumes it}}
}

struct Payload: ~Copyable {}
func takePayload(_ p: consuming Payload) {}

struct CallbackAndPayload: ~Copyable {
  var onDone: @callable(once) () -> Void
  var payload: Payload
}

// Both consumes share one destructure, which isn't only for a call.
func testCallAndConsumeFields(_ c: borrowing CallbackAndPayload) {
  // expected-error@-1 {{'c' is borrowed and cannot be consumed}}
  c.onDone() // expected-note {{consumed here}}
  takePayload(c.payload)
}

// A borrowed at-most-once value can't be called either. It can be inspected
// and borrowed again.

func inspectAtMostOnce(_ f: borrowing @callable(once) () -> Void) {}
func inspectEscapingAtMostOnce(
  _ f: borrowing @escaping @callable(once) () -> Void
) {}
func run(_ body: () -> Void) { body() }

func borrowedThenCalled(_ f: @callable(once) () -> Void) {
  inspectAtMostOnce(f)
  f()
}

func borrowedByNonescapingClosure(_ f: borrowing @callable(once) () -> Void) {
  run { inspectAtMostOnce(f) }
}

func borrowedQueries(
  _ f: borrowing @escaping @isolated(any) @callable(once) () -> Void
) -> (any Actor)? {
  _ = type(of: f)
  return f.isolation
}

func consumeIsolated(
  _ f: consuming @escaping @isolated(any) @callable(once) () -> Void
) {}
func consumeIsolatedAsync(
  _ f: consuming @escaping @isolated(any) @callable(once) () async -> Void
) {}

// Reading the isolation of a function borrows it, so the function can be
// consumed afterward.
func isolationThenConsumed(
  _ f: consuming @escaping @isolated(any) @callable(once) () -> Void
) -> (any Actor)? {
  let isolation = f.isolation
  consumeIsolated(f)
  return isolation
}

func isolationOfLetThenConsumed(
  _ f: @escaping @isolated(any) @callable(once) () -> Void
) -> (any Actor)? {
  let g = f
  let isolation = g.isolation
  consumeIsolated(g)
  return isolation
}

func isolationOfLetConsumedWhileIsolationIsBound(
  _ f: @escaping @isolated(any) @callable(once) () -> Void
) {
  let g = f
  if let isolation = g.isolation {
    consumeIsolated(g)
    _ = isolation
  }
}

func isolationOfNonescaping(
  _ f: @isolated(any) @callable(once) () -> Void
) -> (any Actor)? {
  f.isolation
}

func isolationOfOwned(
  _ f: __owned @escaping @isolated(any) @callable(once) () -> Void
) -> (any Actor)? {
  f.isolation
}

func isolationOfAsyncThenConsumed(
  _ f: consuming @escaping @isolated(any) @callable(once) () async -> Void
) -> (any Actor)? {
  let isolation = f.isolation
  consumeIsolatedAsync(f)
  return isolation
}

func isolationAfterConsumed(
  _ f: consuming @escaping @isolated(any) @callable(once) () -> Void // expected-error {{'f' used after consume}}
) -> (any Actor)? {
  consumeIsolated(f) // expected-note {{consumed here}}
  return f.isolation // expected-note {{used here}}
}

func borrowedCalled(_ f: borrowing @callable(once) (Int) -> Int) -> Int {
  // expected-error@-1 {{'f' is borrowed and cannot be called}}
  f(1) // expected-note {{called here; calling a '@callable(once)' function consumes it}}
}

func borrowedThrowingCalled(
  _ f: borrowing @callable(once) () throws -> Void
) throws {
  // expected-error@-2 {{'f' is borrowed and cannot be called}}
  try f() // expected-note {{called here; calling a '@callable(once)' function consumes it}}
}

func borrowedCapturedAndCalled(_ f: borrowing @callable(once) () -> Void) {
  // expected-error@-1 {{non-'Copyable' 'f' cannot be consumed when captured by an escaping closure or borrowed by a non-'Escapable' type}}
  run { f() } // expected-note {{called here; calling a '@callable(once)' function consumes it}}
}

func borrowedCalledOrConsumed(
  _ b: Bool, _ f: borrowing @callable(once) () -> Void
) {
  // expected-error@-2 {{'f' is borrowed and cannot be consumed}}
  if b {
    f() // expected-note {{called here; calling a '@callable(once)' function consumes it}}
  } else {
    let _ = f // expected-note {{consumed here}}
  }
}

func borrowedReturned(
  _ f: borrowing @escaping @callable(once) () -> Void
  // expected-error@-1 {{'f' is borrowed and cannot be consumed}}
) -> @callable(once) () -> Void {
  return f // expected-note {{consumed here}}
}

func borrowedCapturedByEscapingClosure(
  _ f: borrowing @escaping @callable(once) () -> Void
) {
  // expected-error@-2 {{'f' cannot be captured by an escaping closure since it is a borrowed parameter}}
  let g: () -> Void = { inspectEscapingAtMostOnce(f) }
  // expected-note@-1 {{closure capturing 'f' here}}
  g()
}

// A parameter or constant that holds a non-escaping noncopyable function is
// bound as a value, so any closure that captures it captures it by value.

func borrowAtMostOnce(_ f: borrowing @callable(once) () -> Void) {}
func takeEscapingClosure(_ c: @escaping () -> Void) {}
func borrowAtMostOnceAsync(
  _ f: borrowing @callable(once) () -> Void
) async -> Int { 0 }

func capturedByLocalFunction(_ f: @callable(once) () -> Void) {
  func local() { borrowAtMostOnce(f) }
  local()
}

func constantCapturedByLocalFunction(_ f: @callable(once) () -> Void) {
  let g = f
  func local() { borrowAtMostOnce(g) }
  local()
}

func capturedByAsyncLet(_ f: @callable(once) () -> Void) async {
  async let result = borrowAtMostOnceAsync(f)
  _ = await result
}

func capturedByEscapingClosure(_ f: @callable(once) () -> Void) {
  takeEscapingClosure { f() }
  // expected-error@-1 {{escaping closure captures non-escaping value}}
  // expected-note@-2 {{captured here}}
}

// Diagnostics about a constant that's bound as a value point at the constant.
func constantConsumedTwice(_ f: @callable(once) () -> Void) {
  let g = consume f // expected-error {{'g' called more than once}}
  g() // expected-note {{called here}}
  g() // expected-note {{called again here}}
}
