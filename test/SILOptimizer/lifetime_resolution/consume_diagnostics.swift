// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -verify %s

// Use-after-consume diagnostics from LifetimeResolution. Each error is reported at
// the offending use, with notes at every consume that reaches it explaining why it
// consumes, and suggestions for how to avoid consuming.

class C {}
func use(_ c: C) {}
func take(_ c: __owned C) {}

struct NC: ~Copyable {
  var c: C
  consuming func eat() {}
  borrowing func look() {}
}
func takeNC(_ x: consuming NC) {} // expected-note 12 {{consider making this parameter 'borrowing' if 'takeNC' does not need ownership of it}} {{18-27=borrowing}}
func useNC(_ x: borrowing NC) {}
func takeAndUse(_ a: consuming NC, _ b: borrowing NC) {} // expected-note {{consider making this parameter 'borrowing' if 'takeAndUse' does not need ownership of it}} {{22-31=borrowing}}
func takeGeneric<T: ~Copyable>(_ t: consuming T) {} // expected-note {{consider making this parameter 'borrowing' if 'takeGeneric' does not need ownership of it}}
func useGeneric<T: ~Copyable>(_ t: borrowing T) {}

func usedAfterConsume() {
  let x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  takeNC(x) // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  useNC(x) // expected-error {{'x' used after consume}}
}

func usedAfterConsumeLets() {
  let x = NC(c: C())     // expected-note {{'x' declared here with noncopyable type 'NC'}}
  let y = x              // expected-note {{consumed here}}
  useNC(x)                    // expected-error {{'x' used after consume}}
  _ = y
}

func multiAssignConsume(_ x: inout NC) {  // expected-note {{'x' declared here with noncopyable type 'NC'}}
  var y = NC(c: C())
  y = x            // expected-note {{consumed here}}
  y = x            // expected-error {{'x' consumed more than once}}
  _ = y
}

func inoutOwnedArgConsumedTwice(_ x: inout NC) { // expected-note {{'x' declared here with noncopyable type 'NC'}}
  takeNC(x)  // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  takeNC(x)  // expected-error {{'x' consumed more than once}}
  x = NC(c: C())
}

func inoutReturned(_ x: inout NC) -> NC {
  let y = x
  x = NC(c: C())
  return y
}

func consumedTwice() {
  let x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  takeNC(x) // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  takeNC(x) // expected-error {{'x' consumed more than once}}
}

func consumedInLoop(_ b: Bool) {
  let x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  while b {
    takeNC(x) // expected-error {{'x' consumed in a loop}}
  }
}

func consumedAndUsedAtOnce() {
  let x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  takeAndUse(x, x) // expected-note {{consumed here; 'takeAndUse' takes ownership of this argument}}
                   // expected-error@-1 {{'x' consumed and used at the same time}}
}

// A use reached by several consumes is reported once, noting each consume.
func consumedOnEitherBranch(_ b: Bool) {
  let x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  if b {
    takeNC(x) // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  } else {
    takeNC(x) // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  }
  useNC(x) // expected-error {{'x' used after consume}}
}

func consumedOnOneBranch(_ b: Bool) {
  let x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  if b {
    takeNC(x) // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  }
  useNC(x) // expected-error {{'x' used after consume}}
}

func consumedByMethod() {
  let x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  x.eat() // expected-note {{consumed here by call to consuming method 'eat()'}}
  x.look() // expected-error {{'x' used after consume}}
}

func consumeOperator() {
  let x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  _ = consume x // expected-note {{consumed here}}
  useNC(x) // expected-error {{'x' used after consume}}
}

func consumedGeneric<T: ~Copyable>(_ t: consuming T) { // expected-note {{'t' declared here with noncopyable type 'T'}}
  takeGeneric(t) // expected-note {{consumed here; 'takeGeneric' takes ownership of this argument}}
  useGeneric(t) // expected-error {{'t' used after consume}}
}

func inoutNotReinitialized(_ x: inout NC) { // expected-note {{'x' declared here with noncopyable type 'NC'}}
  takeNC(x) // expected-error {{missing reinitialization of inout parameter 'x' after consume}}
}

func inoutReinitialized(_ x: inout NC) {
  takeNC(x)
  x = NC(c: C())
}

func inoutConsumeOperator(_ s: inout String) {
  if .random() {
    _ = consume s // expected-error {{missing reinitialization of inout parameter 's' after consume}} // expected-note {{write 'copy s' to keep 's' valid after this consume}}
  }
}

// --- inout parameters that are not reinitialized when an error is thrown ---

struct E: Error {}
func mayThrow() throws {}

struct ArrayBuffer {
  var pending: [UInt8] = []

  mutating func flush(to sink: (consuming [UInt8]) throws -> Void) rethrows {
    let bytes = consume pending // expected-error {{missing reinitialization of inout parameter 'self.pending' after consume}} // expected-note {{write 'copy self.pending' to keep 'self.pending' valid after this consume}}
    try sink(bytes) // expected-note@:9 {{if this call throws, the function exits without reinitializing 'self.pending'}}
    pending = []
  }
}

func inoutExplicitThrow(_ s: inout String, _ b: Bool) throws {
  _ = consume s // expected-error {{missing reinitialization of inout parameter 's' after consume}} // expected-note {{write 'copy s' to keep 's' valid after this consume}}
  if b { throw E() } // expected-note@:10 {{the function exits here by throwing an error without reinitializing 's'}}
  s = ""
}

func inoutTypedThrow(_ s: inout String, _ b: Bool) throws(E) {
  _ = consume s // expected-error {{missing reinitialization of inout parameter 's' after consume}} // expected-note {{write 'copy s' to keep 's' valid after this consume}}
  if b {
    throw E() // expected-note@:5 {{the function exits here by throwing an error without reinitializing 's'}}
  }
  s = ""
}

// Both calls share the block that throws, so the note points at the first call on the way there.
func inoutSeveralThrowingCalls(_ s: inout String) throws {
  defer { _ = 0 }
  _ = consume s // expected-error {{missing reinitialization of inout parameter 's' after consume}} // expected-note {{write 'copy s' to keep 's' valid after this consume}}
  try mayThrow() // expected-note {{if this call throws, the function exits without reinitializing 's'}}
  try mayThrow()
  s = ""
}

func inoutRethrowFromCatch(_ s: inout String) throws {
  _ = consume s // expected-error {{missing reinitialization of inout parameter 's' after consume}} // expected-note {{write 'copy s' to keep 's' valid after this consume}}
  do {
    try mayThrow() // expected-note {{if this call throws, the function exits without reinitializing 's'}}
  } catch {
    throw E()
  }
  s = ""
}

func inoutCaughtError(_ s: inout String) throws {
  _ = consume s // expected-error {{missing reinitialization of inout parameter 's' after consume}} // expected-note {{write 'copy s' to keep 's' valid after this consume}}
  do {
    try mayThrow()
    s = ""
  } catch {}
}

func inoutReinitializedBeforeThrowing(_ s: inout String) throws {
  _ = consume s
  s = ""
  try mayThrow()
}

func inoutNoncopyableThrow(_ x: inout NC) throws { // expected-note {{'x' declared here with noncopyable type 'NC'}}
  _ = consume x // expected-error {{missing reinitialization of inout parameter 'x' after consume}}
  try mayThrow() // expected-note {{if this call throws, the function exits without reinitializing 'x'}}
  x = NC(c: C())
}

// --- inout parameters that are not reinitialized before an early return ---

extension ArrayBuffer {
  mutating func earlyReturn() {
    _ = consume pending // expected-error {{missing reinitialization of inout parameter 'self.pending' after consume}} // expected-note {{write 'copy self.pending' to keep 'self.pending' valid after this consume}}
    guard .random() else { return } // expected-note@:28 {{the function returns here without reinitializing 'self.pending'}}
    pending = []
  }
}

func inoutEarlyReturnValue(_ s: inout String, _ b: Bool) -> Int {
  _ = consume s // expected-error {{missing reinitialization of inout parameter 's' after consume}} // expected-note {{write 'copy s' to keep 's' valid after this consume}}
  if b {
    return 1 // expected-note@:5 {{the function returns here without reinitializing 's'}}
  }
  s = ""
  return 0
}

func inoutEarlyReturnWithDefer(_ s: inout String, _ b: Bool) {
  defer { _ = 0 }
  _ = consume s // expected-error {{missing reinitialization of inout parameter 's' after consume}} // expected-note {{write 'copy s' to keep 's' valid after this consume}}
  if b { return } // expected-note {{the function returns here without reinitializing 's'}}
  s = ""
}

// Reaching the end of the function needs no note.
func inoutFallsOffTheEnd(_ s: inout String, _ b: Bool) {
  _ = consume s // expected-error {{missing reinitialization of inout parameter 's' after consume}} // expected-note {{write 'copy s' to keep 's' valid after this consume}}
  if b { s = "" }
}

// --- copyable values with the explicit `consume` operator ---

func copyableUsedAfterConsume() {
  let x = C()
  _ = consume x // expected-note {{consumed here}} // expected-note {{write 'copy x' to keep 'x' valid after this consume}}
  use(x) // expected-error {{'x' used after consume}}
}

func copyableConsumedIntoParameter() {
  let x = C()
  take(consume x) // expected-note {{consumed here}} // expected-note {{write 'copy x' to keep 'x' valid after this consume}}
  use(x) // expected-error {{'x' used after consume}}
}

func copyableConsumedInLoop(_ b: Bool) {
  let x = C()
  while b {
    _ = consume x // expected-error {{'x' consumed in a loop}} // expected-note {{write 'copy x' to keep 'x' valid after this consume}}
  }
}

func copyableCapturedAfterConsume() {
  var x = C()
  _ = consume x // expected-note {{consumed here}} // expected-note {{write 'copy x' to keep 'x' valid after this consume}}
  let g = { use(x) } // expected-error {{'x' used after consume}}
  g()
  x = C()
}

func genericCopyable<T>(_ t: T) {
  let x = t
  _ = consume x // expected-note {{consumed here}} // expected-note {{write 'copy x' to keep 'x' valid after this consume}}
  useGeneric(x) // expected-error {{'x' used after consume}}
}

// --- writing `consume copy` keeps the value valid ---

func copyableConsumeCopyThenUse() {
  let x = C()
  _ = consume copy x
  use(x)
}

func copyableConsumeCopyIntoParameter() {
  let x = C()
  take(consume copy x)
  use(x)
}

func copyableConsumeCopyInLoop(_ b: Bool) {
  let x = C()
  while b {
    _ = consume copy x
  }
}

func genericConsumeCopyThenUse<T>(_ t: T) {
  let x = t
  _ = consume copy x
  useGeneric(x)
}

// --- fields ---

struct Pair { var a: C; var b: C }

func fieldUsedAfterConsume() {
  var p: Pair
  p = Pair(a: C(), b: C())
  _ = consume p.a // expected-note {{consumed here}} // expected-note {{write 'copy p.a' to keep 'p.a' valid after this consume}}
  use(p.a) // expected-error {{'p.a' used after consume}}
  use(p.b)
}

func tupleElementUsedAfterConsume() {
  var t: (first: C, second: C)
  t = (C(), C())
  _ = consume t.first // expected-note {{consumed here}} // expected-note {{write 'copy t.first' to keep 't.first' valid after this consume}}
  use(t.first) // expected-error {{'t.first' used after consume}}
}

func usedAfterPartialConsume() {
  var p: Pair
  p = Pair(a: C(), b: C())
  _ = consume p.a // expected-note {{partially consumed here}} // expected-note {{write 'copy p' to keep 'p' valid after this consume}}
  let q = p // expected-error {{cannot use 'p' after partial consume}}
  _ = q
}

func fieldOfValueUsedAfterConsume() {
  let p = Pair(a: C(), b: C())
  _ = consume p // expected-note {{consumed here}} // expected-note {{write 'copy p' to keep 'p' valid after this consume}}
  use(p.a) // expected-error {{'p' used after consume}}
}

struct NCPair: ~Copyable { var a: NC; var b: NC }

func ncConsumeOneFieldUseOther(_ p: consuming NCPair) {
  takeNC(p.a)
  useNC(p.b)
}

func ncFieldUsedAfterConsume(_ p: consuming NCPair) { // expected-note {{'p' declared here with noncopyable type 'NCPair'}}
  takeNC(p.a) // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  useNC(p.a) // expected-error {{'p.a' used after consume}}
}

// --- consumes into other bindings ---

func copyableConsumedIntoBindingTwice() {
  let x = C()
  let a = consume x // expected-note {{consumed here}} // expected-note {{write 'copy x' to keep 'x' valid after this consume}}
  let b = consume x // expected-error {{'x' consumed more than once}}
  use(a)
  use(b)
}

// --- the explanatory notes appear once per variable and parameter ---

func severalErrors(_ b: Bool) {
  let x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  takeNC(x) // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  takeNC(x) // expected-error {{'x' consumed more than once}}
            // expected-note@-1 {{consumed here; 'takeNC' takes ownership of this argument}}
  useNC(x) // expected-error {{'x' used after consume}}
}

// --- closure captures must be reinitialized before the closure returns ---

func callNonEscaping(_ f: () -> ()) { f() }
var escapedClosure: () -> () = {}
func callEscaping(_ f: @escaping () -> ()) { escapedClosure = f }

func captureNotReinitialized() {
  var x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  callNonEscaping {
    takeNC(x) // expected-error {{missing reinitialization of closure capture 'x' after consume}}
  }
  x = NC(c: C())
  useNC(x)
}

func captureReinitialized() {
  var x = NC(c: C())
  callNonEscaping {
    takeNC(x)
    x = NC(c: C())
  }
  useNC(x)
}

func captureConsumedBeforeTrap() {
  var x = NC(c: C())
  callNonEscaping {
    takeNC(x)
    fatalError()
  }
  x = NC(c: C())
  useNC(x)
}

func consumingCaptureNotReinitialized(_ x: consuming NC) { // expected-note {{'x' declared here with noncopyable type 'NC'}}
  callNonEscaping {
    takeNC(x) // expected-error {{missing reinitialization of closure capture 'x' after consume}}
  }
}

func consumingCaptureBorrowed(_ x: consuming NC) {
  callNonEscaping { useNC(x) }
}

func copyableCaptureConsumeOperator() {
  var c = C()
  callNonEscaping {
    _ = consume c // expected-error {{missing reinitialization of closure capture 'c' after consume}} // expected-note {{write 'copy c' to keep 'c' valid after this consume}}
  }
  c = C()
  use(c)
}

func copyableCaptureConsumeOperatorReinitialized() {
  var c = C()
  callNonEscaping {
    _ = consume c
    c = C()
  }
  use(c)
}

func consumingCopyableCapture(_ c: consuming C) {
  callNonEscaping {
    take(c) // expected-error {{missing reinitialization of closure capture 'c' after consume}} // expected-note {{write 'copy c' to keep 'c' valid after this consume}}
  }
}

func consumingCopyableCaptureExplicitCopy(_ c: consuming C) {
  callNonEscaping { take(copy c) }
}

func escapingCaptureNotReinitialized(_ x: consuming NC) { // expected-note {{'x' declared here with noncopyable type 'NC'}}
  callEscaping {
    takeNC(x) // expected-error {{missing reinitialization of closure capture 'x' after consume}}
  }
}

func escapingCaptureReinitialized(_ x: consuming NC) {
  callEscaping {
    takeNC(x)
    x = NC(c: C())
  }
}

func escapingCaptureBorrowed(_ x: consuming NC) {
  callEscaping { useNC(x) }
}

func escapingCopyableCapture(_ c: consuming C) {
  callEscaping {
    take(c) // expected-error {{missing reinitialization of closure capture 'c' after consume}} // expected-note {{write 'copy c' to keep 'c' valid after this consume}}
  }
}

func escapingCopyableCaptureExplicitCopy(_ c: consuming C) {
  callEscaping { take(copy c) }
}

func escapingCaptureConsumeOperator() {
  var c = C()
  callEscaping {
    _ = consume c // expected-error {{missing reinitialization of closure capture 'c' after consume}} // expected-note {{write 'copy c' to keep 'c' valid after this consume}}
  }
  c = C()
  use(c)
}

func escapingCaptureConsumeOperatorReinitialized() {
  var c = C()
  callEscaping {
    _ = consume c
    c = C()
  }
  use(c)
}

// --- existentials ---

protocol P: ~Copyable {
  consuming func con()
  mutating func mut()
}
struct PBox: ~Copyable { var e: any P & ~Copyable }
func takeP(_ x: consuming any P & ~Copyable) {} // expected-note 2 {{consider making this parameter 'borrowing' if 'takeP' does not need ownership of it}}

extension PBox {
  mutating func consumeWithoutReinit() {
    e.con() // expected-error {{missing reinitialization of inout parameter 'self.e' after consume}}
  }
}

func existentialMutatedAfterConsume(_ x: consuming any P & ~Copyable) { // expected-note {{'x' declared here with noncopyable type 'any P & ~Copyable'}}
  takeP(x) // expected-note {{consumed here; 'takeP' takes ownership of this argument}}
  x.mut() // expected-error {{'x' used after consume}}
}

func existentialConsumedInLoop(_ x: consuming any P & ~Copyable) { // expected-note {{'x' declared here with noncopyable type 'any P & ~Copyable'}}
  for _ in 0..<3 {
    x.con() // expected-error {{'x' consumed in a loop}}
  }
}

func existentialBorrowedConsumed(_ x: borrowing any P & ~Copyable) { // expected-note {{make 'x' a 'consuming' parameter to take ownership of it}}
  takeP(x) // expected-error {{'x' is borrowed and cannot be consumed}}
}

func existentialInoutNotReinitialized(_ x: inout any P & ~Copyable) { // expected-note {{'x' declared here with noncopyable type 'any P & ~Copyable'}}
  x.con() // expected-error {{missing reinitialization of inout parameter 'x' after consume}}
}

func existentialInoutReinitializedOnOneBranch(_ x: inout any P & ~Copyable, _ y: consuming any P & ~Copyable, _ b: Bool) { // expected-note {{'x' declared here with noncopyable type 'any P & ~Copyable'}}
  x.con() // expected-error {{missing reinitialization of inout parameter 'x' after consume}}
  if b {
    x = y
  }
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-lifetime-resolution -verify %s
