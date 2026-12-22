// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -verify %s

// Use-after-consume / use-before-init diagnostics emitted by LifetimeResolution
// and DiagnoseResolvedLifetimes.

class C {}
func use(_ c: C) {}
func take(_ c: __owned C) {}

// A loadable noncopyable type: it just wraps a class reference.
struct NC: ~Copyable { let c: C }
func useNC(_ x: borrowing NC) {}
func takeNC(_ x: consuming NC) {} // expected-note 5 {{consider making this parameter 'borrowing' if 'takeNC' does not need ownership of it}}

func useBeforeInitOnOnePath(_ b: Bool) {
  let x: C // expected-note {{constant defined here}}
  if b {
    x = C()
    take(x)
  }
  use(x) // expected-error {{constant 'x' used before being initialized}}
}

func lastUseOnOneBranchConsumes(_ b: Bool) {
  let x: C
  x = C()
  if b {
    take(x)
    return
  }
  use(x)
}

func borrowThenConsume() {
  let x: C
  x = C()
  use(x)
  take(x)
}

func borrowThenConsumeInline() {
  let x = C()
  use(x)
  take(x)
}

func consumeThenUse() {
  let x: C
  x = C()
  take(x)   // interior consume: legal, C is copyable
  use(x)    // still live via the copy above
}

func consumeOnBothBranches(_ b: Bool) {
  let x: C
  x = C()
  if b {
    take(x)
  } else {
    take(x)
  }
}

func initOnBothBranches(_ b: Bool) {
  let x: C
  if b {
    x = C()
  } else {
    x = C()
  }
  use(x)    // valid: initialized on every path
  take(x)
}

func consumeInLoop(_ b: Bool) {
  let x: C
  x = C()
  while b {
    take(x)   // consumed once per iteration; legal, C is copyable
  }
}

func consumeOperatorInLoop(_ b: Bool) {
  let x: C
  x = C()
  while b {
    _ = consume x  // expected-error {{'x' consumed in a loop}} // expected-note {{write 'copy x' to keep 'x' valid after this consume}}
  }
}

// A copyable `var` is backed by an alloc_box, unlike a `let`'s alloc_stack.

func varReassignAfterConsume() {
  var x: C
  x = C()
  take(x)   // consume
  x = C()   // reassign revives x, so the consume above is a last use
  use(x)    // valid: reads the reassigned value
}

func varUseBeforeInit(_ b: Bool) {
  var x: C // expected-note {{variable defined here}}
  if b { x = C() }
  use(x) // expected-error {{variable 'x' used before being initialized}}
}

// The explicit `consume` operator on a copyable value. We diagnose it as an error.
func consumeOperatorCopyable() {
  let x: C
  x = C()
  _ = consume x // expected-note {{consumed here}} // expected-note {{write 'copy x' to keep 'x' valid after this consume}}
  use(x)    // expected-error {{'x' used after consume}}
}

// In contrast to the above, simply having a consuming use means we should implicitly copy it.
func copyableConsumingUse() {
  let x: C
  x = C()
  take(x)
  use(x)
}

func consumeOfCopyableLet() {
  let p = C()
  _ = consume p  // expected-note {{consumed here}} // expected-note {{write 'copy p' to keep 'p' valid after this consume}}
  _ = p          // expected-error {{'p' used after consume}}
}

func consumeOfCopyableLetIntoBinding() {
  let p = C()
  let q = consume p  // expected-note {{consumed here}} // expected-note {{write 'copy p' to keep 'p' valid after this consume}}
  _ = p              // expected-error {{'p' used after consume}}
  use(q)
}

func inoutConsume_error(_ s: inout String) {
  if .random() {
    _ = consume s  // expected-error {{missing reinitialization of inout parameter 's' after consume}} // expected-note {{write 'copy s' to keep 's' valid after this consume}}
  }
}
func inoutConsume_fixed(_ s: inout String) {
  if .random() {
    _ = consume s
    s = ""
  }
  return
}

// --- simple ~Copyable (loadable), backed by alloc_box ---

func ncUseAfterConsume() {
  let x: NC // expected-note {{'x' declared here with noncopyable type 'NC'}}
  x = NC(c: C())
  takeNC(x)  // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  useNC(x)   // expected-error {{'x' used after consume}}
}

func ncBorrowThenConsume() {
  let x: NC
  x = NC(c: C())
  useNC(x)   // borrow
  takeNC(x)  // valid: last use, consumes ownership
}

func ncUseBeforeInit(_ b: Bool) {
  let x: NC // expected-note {{constant defined here}}
  if b { x = NC(c: C()) }
  useNC(x)   // expected-error {{constant 'x' used before being initialized}}
}

func ncVarReinitAfterConsume() {
  var x: NC
  x = NC(c: C())
  takeNC(x)       // consume
  x = NC(c: C())  // reinitialize
  useNC(x)        // valid: reads the reinitialized value
}

func ncConsumeOnOneBranchUninitOnOther(_ b: Bool) {
  let x: NC // expected-note {{constant defined here}} expected-note {{'x' declared here with noncopyable type 'NC'}}
  if b {
    x = NC(c: C())
    takeNC(x)  // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
    useNC(x)   // expected-error {{'x' used after consume}}
  } else {
    useNC(x)   // expected-error {{constant 'x' used before being initialized}}
  }
}

// Consumed on only one path, then used at the merge: an error on the `b` path.
func ncConditionalConsumeThenUse(_ b: Bool) {
  let x: NC // expected-note {{'x' declared here with noncopyable type 'NC'}}
  x = NC(c: C())
  if b {
    takeNC(x)  // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  }
  useNC(x)     // expected-error {{'x' used after consume}}
}

// Consumed as the last use on every path, with no use after the merge: valid.
func ncConsumePerBranch(_ b: Bool) {
  let x: NC
  x = NC(c: C())
  if b {
    takeNC(x)  // last use on this path
  } else {
    useNC(x)   // borrow
    takeNC(x)  // last use on this path
  }
}

// --- the explicit `consume` operator on a ~Copyable value ---

// `consume x` ends x's lifetime; using it afterwards is an error.
func ncConsumeOperatorThenUse() {
  let x: NC // expected-note {{'x' declared here with noncopyable type 'NC'}}
  x = NC(c: C())
  _ = consume x       // expected-note {{consumed here}}
  useNC(x)            // expected-error {{'x' used after consume}}
}

// Binding the consumed value: still a use-after-consume of x; the new binding is fine.
func ncConsumeOperatorLetBinding() {
  let x: NC // expected-note {{'x' declared here with noncopyable type 'NC'}}
  x = NC(c: C())
  let y = consume x   // expected-note {{consumed here}}
  useNC(x)            // expected-error {{'x' used after consume}}
  useNC(y)
}

// `consume` then reinitialize a `var`: valid, x is live again at the use.
func ncConsumeOperatorReinit() {
  var x: NC
  x = NC(c: C())
  _ = consume x       // consume
  x = NC(c: C())      // reinitialize
  useNC(x)            // valid
}

// `consume` as the genuine last use: valid.
func ncConsumeOperatorLastUse() {
  let x: NC
  x = NC(c: C())
  useNC(x)
  _ = consume x       // valid: last use
}

// --- box-backed ~Copyable locals initialized with a value (no mark_uninitialized) ---

// A ~Copyable `let` initialized inline is backed by an `alloc_box` (with an
// initial `store [init]` and no `mark_uninitialized`); the double consume must
// still be diagnosed.
func ncInitializedLetDoubleConsume() {
  let x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  takeNC(x)  // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  takeNC(x)  // expected-error {{'x' consumed more than once}}
}

func ncInitializedLetConsumeOperator() {
  let x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  _ = consume x       // expected-note {{consumed here}}
  useNC(x)            // expected-error {{'x' used after consume}}
}

// A `consuming` parameter is likewise backed by an `alloc_box` initialized with
// the incoming argument, with no `mark_uninitialized`.
func ncConsumingParamDoubleConsume(_ x: consuming NC) { // expected-note {{'x' declared here with noncopyable type 'NC'}}
  takeNC(x)  // expected-note {{consumed here; 'takeNC' takes ownership of this argument}}
  takeNC(x)  // expected-error {{'x' consumed more than once}}
}

// --- field sensitivity (copyable aggregates) ---
//
// Demand is tracked per leaf subelement, so consuming one field does not affect
// another. Consuming `p.a` leaves `p.b` live (a whole-value analysis would instead
// reject the use of `p.b`), and reusing the *same* consumed field is diagnosed as a
// use-after-consume that names the binding and points at the offending later use.

struct Pair { var a: C; var b: C }

func fieldConsumeThenUseOther() {
  let p = Pair(a: C(), b: C())
  _ = consume p.a
  use(p.b)   // valid: distinct field
}

func fieldUseOtherThenConsume() {
  let p = Pair(a: C(), b: C())
  use(p.b)
  _ = consume p.a   // valid: last use of a, b already read
}

func tupleElementConsumeThenUseOther() {
  let t = (C(), C())
  _ = consume t.0
  use(t.1)   // valid: distinct element
}

func fieldUseAfterConsume() {
  var p: Pair
  p = Pair(a: C(), b: C())
  _ = consume p.a   // expected-note {{consumed here}} // expected-note {{write 'copy p.a' to keep 'p.a' valid after this consume}}
  use(p.a)          // expected-error {{'p.a' used after consume}}
  use(p.b)          // valid: distinct field
}

func tupleElementUseAfterConsume() {
  var t: (C, C)
  t = (C(), C())
  _ = consume t.0   // expected-note {{consumed here}} // expected-note {{write 'copy t.0' to keep 't.0' valid after this consume}}
  use(t.0)          // expected-error {{'t.0' used after consume}}
  use(t.1)          // valid: distinct element
}

func trivialUseBeforeInit() {
  var t: (Int, Int)  // expected-note {{variable defined here}}
  t.0 = 1
  _ = t.1  // expected-error {{variable 't.1' used before being initialized}}
  _ = t.0


  var control_flow: Int  // expected-note {{variable defined here}}
  if .random() {
    control_flow = 1
  }
  _ = control_flow  // expected-error {{variable 'control_flow' used before being initialized}}


  let deferredLet: Int  // expected-note {{constant defined here}}
  if .random() { deferredLet = 1 }
  _ = 1 + deferredLet  // expected-error {{constant 'deferredLet' used before being initialized}}

  // Until we have lifetimes for trivial types, we should expect a warning for any consumes
  var x: Int
  x = 5
  _ = consume x  // expected-warning {{'consume' applied to bitwise-copyable type 'Int' has no effect}}
  _ = x
}

struct EmptyStruct {
  init() {}
}

enum EmptyEnum {
  case empty
  init() {}  // expected-error {{'self.init' isn't called on all paths before returning from initializer}}
}

class EmptyClass {
  init() {}
}

func testEmpties_ubi() {
  let s: EmptyStruct  // expected-note {{defined here}}
  _ = s  // expected-error {{used before being initialized}}

  let e: EmptyEnum // expected-note {{defined here}}
  _ = e // expected-error {{used before being initialized}}

  let c: EmptyClass // expected-note {{defined here}}
  _ = c // expected-error {{used before being initialized}}
}

func testEmpties_uac() {
  let s: EmptyStruct
  s = EmptyStruct()
  _ = consume s  // expected-warning {{'consume' applied to bitwise-copyable type}}
  _ = s

  let e: EmptyEnum
  e = EmptyEnum()
  _ = consume e  // expected-warning {{'consume' applied to bitwise-copyable type}}
  _ = e

  let c: EmptyClass
  c = EmptyClass()
  _ = consume c  // expected-note {{consumed here}} // expected-note {{write 'copy c' to keep 'c' valid after this consume}}
  _ = c          // expected-error {{'c' used after consume}}
}

enum UninhabitedEnum {
  init() { }  // expected-error {{'self.init' isn't called on all paths before returning from initializer}}
  init(fixed: Void) { fatalError() }
}

func testUninhabited() {
  let e: UninhabitedEnum
  e = UninhabitedEnum()  // expected-warning {{will never be executed}}  // expected-note {{a call to a never-returning function}}
  _ = consume e // expected-warning {{'consume' applied to bitwise-copyable type}}
  _ = e
}

struct Point {
  var x: Int = 0
  var y: Int // expected-note 2 {{'self.y' not initialized}}
  init(oops: ()) {} // expected-error {{return from initializer without initializing all stored properties}}
  init(stillOops: ()) { self.x = 0 }  // expected-error {{return from initializer without initializing all stored properties}}
  init(correct: ()) { self.y = 0 }
}


// FIXME: this case is still missing diagnostics! (rdar://188752216)
func consumeCopyableFields() {
  let p = Pair(a: C(), b: C())
  _ = consume p.a
  _ = p.a
}


func testStringSwitch(_ s: String) -> Int {
  switch s {
  case "Swift": return 0
  case "C++": return 1
  default: return 99
  }
}

func testArray(_ s: Array<String>) -> String {
  return s[0]
}


struct Initializers: ~Copyable {
  let x: C
  init(test: Void) throws {
    self.x = try Self.f()
    _ = self    // expected-note {{consumed here}}
    try self.doStuff()  // expected-error {{'self' used after consume}}
  }
  private func doStuff() throws {}

  private static func f() throws -> C { C() }
}
struct TrivialPair { var a: Int; var b: Int }
struct TrivialNested { var p: TrivialPair; var c: Int }
func useNested(_ n: TrivialNested) {}

// A single use that reads several uninitialized leaves is diagnosed once.
func multiLeafUseBeforeInit() {
  let n: TrivialNested  // expected-note {{constant defined here}}
  useNested(n)  // expected-error {{constant 'n' used before being initialized}}

  var m: TrivialNested  // expected-note {{variable defined here}}
  m.p.a = 1
  useNested(m)  // expected-error {{variable 'm.p.b' used before being initialized}}
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-lifetime-resolution -verify %s
