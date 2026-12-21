// RUN: %target-run-simple-swift(-enable-experimental-feature SingleYieldFunctions -enable-experimental-feature Lifetimes) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -enable-experimental-feature SingleYieldFunctions -enable-experimental-feature Lifetimes) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all -enable-experimental-feature SingleYieldFunctions -enable-experimental-feature Lifetimes) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_SingleYieldFunctions
// REQUIRES: swift_feature_Lifetimes

struct Holder {
  var value = "a string too long to be small"

  func owned() -> yield String {
    yield value
  }

  func borrowed() -> yield borrow String {
    yield value
  }

  mutating func mutable() -> yield inout String {
    print("mutable: begin")
    yield &value
    print("mutable: end")
  }
}

func append(_ s: inout String) {
  print("append")
  s += ", now longer"
}

var h = Holder()

// CHECK: owned: a string too long to be small
print("owned:", h.owned())

// CHECK-NEXT: borrowed: a string too long to be small
let b: String = h.borrowed()
print("borrowed:", b)

struct Resource: ~Copyable {
  var name: String
}

struct Owner: ~Copyable {
  var resource: Resource

  borrowing func borrowed() -> yield borrow Resource {
    yield resource
  }

  mutating func mutable() -> yield inout Resource {
    print("noncopyable mutable: begin")
    yield &resource
    print("noncopyable mutable: end")
  }
}

func show(_ r: borrowing Resource) {
  print("noncopyable borrowed:", r.name)
}

func rename(_ r: inout Resource) {
  print("rename")
  r.name += ", renamed"
}

func makeResource(_ name: String) -> yield Resource {
  yield Resource(name: name)
}

func consumeResource(_ r: consuming Resource) {
  print("noncopyable owned:", r.name)
}

func testOwnedNoncopyable() {
  let fresh = makeResource("a freshly made resource name")
  consumeResource(fresh)
}

// CHECK-NEXT: noncopyable owned: a freshly made resource name
testOwnedNoncopyable()

var o = Owner(resource: Resource(name: "a noncopyable resource name"))

// CHECK-NEXT: noncopyable borrowed: a noncopyable resource name
show(o.borrowed())

struct Box<T> {
  var value: T

  func owned() -> yield T {
    yield value
  }

  func borrowed() -> yield borrow T {
    yield value
  }

  mutating func mutable() -> yield inout T {
    print("generic mutable: begin")
    yield &value
    print("generic mutable: end")
  }
}

func borrowedValue<T>(_ box: Box<T>) -> T {
  return box.borrowed()
}

var g = Box(value: "a generic string too long to be small")

// CHECK-NEXT: generic owned: a generic string too long to be small
print("generic owned:", g.owned())

// CHECK-NEXT: generic borrowed: a generic string too long to be small
print("generic borrowed:", borrowedValue(g))

struct NCBox<T: ~Copyable>: ~Copyable {
  var value: T

  borrowing func borrowed() -> yield borrow T {
    yield value
  }

  mutating func mutable() -> yield inout T {
    print("generic noncopyable mutable: begin")
    yield &value
    print("generic noncopyable mutable: end")
  }
}

func pass<T: ~Copyable>(_ value: consuming T) -> yield T {
  yield value
}

func withBorrowed<T: ~Copyable>(_ box: borrowing NCBox<T>,
                                _ body: (borrowing T) -> Void) {
  body(box.borrowed())
}

func testOwnedGenericNoncopyable() {
  let passed: Resource = pass(Resource(name: "a passed resource name"))
  consumeResource(passed)
}

var ncb = NCBox(value: Resource(name: "a generic noncopyable resource name"))

// CHECK-NEXT: noncopyable borrowed: a generic noncopyable resource name
show(ncb.borrowed())

// CHECK-NEXT: noncopyable borrowed: a generic noncopyable resource name
withBorrowed(ncb) { show($0) }

// CHECK-NEXT: noncopyable owned: a passed resource name
testOwnedGenericNoncopyable()

struct Label: ~Escapable {
  var text: String

  @_lifetime(immortal)
  init(_ text: String) {
    self.text = text
  }
}

struct Labeler {
  var prefix: String

  func label() -> yield Label {
    yield Label(prefix + " label")
  }
}

struct LabelBox: ~Escapable {
  var label: Label

  @_lifetime(copy label)
  init(_ label: consuming Label) {
    self.label = label
  }

  @_lifetime(copy self)
  borrowing func borrowedLabel() -> yield borrow Label {
    yield label
  }

  @_lifetime(&self)
  mutating func mutableLabel() -> yield inout Label {
    print("nonescapable mutable: begin")
    yield &label
    print("nonescapable mutable: end")
  }
}

func printLabel(_ label: borrowing Label) {
  print("nonescapable:", label.text)
}

func relabel(_ label: inout Label) {
  print("relabel")
  label.text += ", relabeled"
}

func passThrough<T: ~Escapable>(_ t: borrowing T) -> yield borrow T {
  yield t
}

func testNonescapable() {
  let labeler = Labeler(prefix: "an owned nonescapable")
  printLabel(labeler.label())

  let box = LabelBox(Label("a borrowed nonescapable label"))
  printLabel(box.borrowedLabel())

  printLabel(passThrough(box.label))
}

// CHECK-NEXT: nonescapable: an owned nonescapable label
// CHECK-NEXT: nonescapable: a borrowed nonescapable label
// CHECK-NEXT: nonescapable: a borrowed nonescapable label
testNonescapable()

// MARK: - Class dispatch

struct Payload {
  var n = 0
}

class Base {
  var box = Payload()

  func mutableBox() -> yield inout Payload {
    print("Base.mutableBox")
    yield &box
  }

  func borrowedBox() -> yield borrow Payload {
    print("Base.borrowedBox")
    yield box
  }

  func ownedBox() -> yield Payload {
    print("Base.ownedBox")
    yield box
  }
}

class Derived: Base {
  override func mutableBox() -> yield inout Payload {
    print("Derived.mutableBox")
    yield &box
  }

  override func borrowedBox() -> yield borrow Payload {
    print("Derived.borrowedBox")
    yield box
  }

  override func ownedBox() -> yield Payload {
    print("Derived.ownedBox")
    yield box
  }
}

// Each call is the base of a member access.
@inline(never)
func testDispatch(_ c: Base) {
  print(c.borrowedBox().n)
  print(c.ownedBox().n)
}

testDispatch(Base())
// CHECK:      Base.borrowedBox
// CHECK-NEXT: 0
// CHECK-NEXT: Base.ownedBox
// CHECK-NEXT: 0

testDispatch(Derived())
// CHECK-NEXT: Derived.borrowedBox
// CHECK-NEXT: 0
// CHECK-NEXT: Derived.ownedBox
// CHECK-NEXT: 0

// MARK: - Owned noncopyable yields

struct Token: ~Copyable {
  var n = 0
}

struct TokenHolder: ~Copyable {
  var resource = Token()

  borrowing func owned() -> yield Token {
    print("owned: begin")
    yield Token(n: resource.n + 1)
    print("owned: end")
  }
}

var holder = TokenHolder()

func useAndModifyHolder(_ r: borrowing Token) {
  print("use \(r.n)")
  holder.resource.n += 10
}

func showAndModifyHolder(_ n: Int) {
  print("show \(n)")
  holder.resource.n += 10
}

// An owned yield belongs to the caller, so the coroutine and its access to
// `holder` end before the value is used.
@inline(never)
func testOwnedYieldAccess() {
  useAndModifyHolder(holder.owned())
  print(holder.resource.n)
  showAndModifyHolder(holder.owned().n)
  print(holder.resource.n)
}

testOwnedYieldAccess()
// CHECK:      owned: begin
// CHECK-NEXT: owned: end
// CHECK-NEXT: use 1
// CHECK-NEXT: 10
// CHECK-NEXT: owned: begin
// CHECK-NEXT: owned: end
// CHECK-NEXT: show 11
// CHECK-NEXT: 20

// MARK: - Variations

// Single-yield functions with copyable, class, generic and noncopyable yields,
// called from every kind of call site, nested and with temporaries. The
// coroutines print when they begin and end, so the output shows when each one
// runs relative to the other arguments of the call.

final class Tracked {
  let name: String
  init(_ name: String) { self.name = name }
  deinit { print("deinit \(name)") }
}

struct VResource: ~Copyable {
  var name: String
  var count = 0
  init(_ name: String) { self.name = name }
  deinit { print("deinit \(name)") }
}

struct Store {
  var n = 0
  var tracked: Tracked

  init(_ name: String) { tracked = Tracked(name) }

  func owned() -> yield Tracked {
    print("owned: begin")
    yield tracked
    print("owned: end")
  }

  func borrowed() -> yield borrow Tracked {
    print("borrowed: begin")
    yield tracked
    print("borrowed: end")
  }

  mutating func mutable() -> yield inout Int {
    print("mutable: begin")
    yield &n
    print("mutable: end")
  }

  static func answer() -> yield Int {
    yield 42
  }
}

struct Table: ~Copyable {
  var row = VResource("row")

  borrowing func borrowedRow() -> yield borrow VResource {
    print("row: begin")
    yield row
    print("row: end")
  }

  mutating func mutableRow() -> yield inout VResource {
    print("mutableRow: begin")
    yield &row
    print("mutableRow: end")
  }
}

struct VBox<T> {
  var value: T

  func owned() -> yield T {
    print("box owned: begin")
    yield value
    print("box owned: end")
  }

  func borrowed() -> yield borrow T {
    print("box borrowed: begin")
    yield value
    print("box borrowed: end")
  }

  mutating func mutable() -> yield inout T {
    print("box mutable: begin")
    yield &value
    print("box mutable: end")
  }
}

struct VNCBox<T: ~Copyable>: ~Copyable {
  var value: T

  borrowing func borrowed() -> yield borrow T {
    print("ncbox borrowed: begin")
    yield value
    print("ncbox borrowed: end")
  }
}

final class Counter {
  var n = 0

  func mutable() -> yield inout Int {
    print("counter: begin")
    yield &n
    print("counter: end")
  }
}

struct Outer {
  var store = Store("outer")

  mutating func inner() -> yield inout Store {
    print("inner: begin")
    yield &store
    print("inner: end")
  }
}

func passInout(_ x: inout Int) -> yield inout Int {
  print("pass: begin")
  yield &x
  print("pass: end")
}

func passBorrow(_ r: borrowing VResource) -> yield borrow VResource {
  print("passBorrow: begin")
  yield r
  print("passBorrow: end")
}

func vMakeResource(_ name: String) -> yield VResource {
  print("make: begin")
  yield VResource(name)
  print("make: end")
}

func forwardRow(_ t: borrowing Table) -> yield borrow VResource {
  print("forwardRow: begin")
  yield t.borrowedRow()
  print("forwardRow: end")
}

func yieldTemporary() -> yield borrow Tracked {
  print("temporary: begin")
  yield Tracked("yielded")
  print("temporary: end")
}

func other(_ label: String) -> Int {
  print(label)
  return 1
}

func show(_ t: Tracked, _ x: Int) { print("show \(t.name) \(x)") }
func showBorrowing(_ t: borrowing Tracked, _ x: Int) { print("showBorrowing \(t.name) \(x)") }
func showResource(_ r: borrowing VResource, _ x: Int) { print("showResource \(r.name) \(x)") }
func consume(_ r: consuming VResource) { print("consume \(r.name)") }
func addInout(_ x: inout Int, _ y: Int) {
  print("addInout")
  x += y
}
func showValue<T>(_ t: T) { print("showValue \(t)") }
func showNC<T: ~Copyable>(_ t: borrowing T) { print("showNC") }

@inline(never)
func testOwned() {
  print("-- owned")
  let s = Store("store")
  // An owned yield is taken and the coroutine resumes before the next argument.
  show(s.owned(), other("other"))
  _ = s.owned()
  print(Store.answer())
  consume(vMakeResource("made"))
  print("-- owned done")
}
// CHECK-LABEL: -- owned
// CHECK-NEXT: owned: begin
// CHECK-NEXT: owned: end
// CHECK-NEXT: other
// CHECK-NEXT: show store 1
// CHECK-NEXT: owned: begin
// CHECK-NEXT: owned: end
// CHECK-NEXT: 42
// CHECK-NEXT: make: begin
// CHECK-NEXT: make: end
// CHECK-NEXT: consume made
// CHECK-NEXT: deinit made
// CHECK-NEXT: -- owned done
// CHECK-NEXT: deinit store

@inline(never)
func testBorrowed() {
  print("-- borrowed")
  let s = Store("store")
  // A copyable borrowed yield is copied, so the coroutine resumes in order.
  show(s.borrowed(), other("other"))
  showBorrowing(s.borrowed(), other("other"))
  print(s.borrowed().name)
  print("-- borrowed done")
}
// CHECK-LABEL: -- borrowed
// CHECK-NEXT: borrowed: begin
// CHECK-NEXT: borrowed: end
// CHECK-NEXT: other
// CHECK-NEXT: show store 1
// CHECK-NEXT: borrowed: begin
// CHECK-NEXT: borrowed: end
// CHECK-NEXT: other
// CHECK-NEXT: showBorrowing store 1
// CHECK-NEXT: borrowed: begin
// CHECK-NEXT: borrowed: end
// CHECK-NEXT: store
// CHECK-NEXT: -- borrowed done
// CHECK-NEXT: deinit store

@inline(never)
func testNoncopyable() {
  print("-- noncopyable")
  let t = Table()
  // A noncopyable borrowed yield stays borrowed for the call, like any
  // borrowed noncopyable argument: after the other arguments.
  showResource(t.borrowedRow(), other("other"))
  print(t.borrowedRow().count)
  print("-- noncopyable done")
}
// CHECK-LABEL: -- noncopyable
// CHECK-NEXT: other
// CHECK-NEXT: row: begin
// CHECK-NEXT: showResource row 1
// CHECK-NEXT: row: end
// CHECK-NEXT: row: begin
// CHECK-NEXT: row: end
// CHECK-NEXT: 0
// CHECK-NEXT: -- noncopyable done
// CHECK-NEXT: deinit row

@inline(never)
func testGeneric() {
  print("-- generic")
  let b = VBox(value: Tracked("boxed"))
  // The owned yield of a generic T is @in, and the call is the base of `.name`.
  showValue(b.owned().name)
  showValue(b.borrowed().name)
  showValue(b.value.name)
  let nc = VNCBox(value: VResource("ncboxed"))
  showNC(nc.borrowed())
  print("-- generic done")
}
// CHECK-LABEL: -- generic
// CHECK-NEXT: box owned: begin
// CHECK-NEXT: box owned: end
// CHECK-NEXT: showValue boxed
// CHECK-NEXT: box borrowed: begin
// CHECK-NEXT: box borrowed: end
// CHECK-NEXT: showValue boxed
// CHECK-NEXT: showValue boxed
// CHECK-NEXT: ncbox borrowed: begin
// CHECK-NEXT: showNC
// CHECK-NEXT: ncbox borrowed: end
// CHECK-NEXT: -- generic done
// The order in which locals are destroyed at the end of a function isn't specified.
// CHECK-DAG: deinit ncboxed
// CHECK-DAG: deinit boxed

@inline(never)
func testNested() {
  print("-- nested")
  // A noncopyable borrowed yield passed to another single-yield function.
  let t = Table()
  showResource(passBorrow(t.borrowedRow()), 7)
  // The callee yields another single-yield function's yield.
  showResource(forwardRow(t), 8)
  // The inner call's argument is accessed only when the calls begin, after the
  // other arguments are evaluated.
  showResource(passBorrow(t.borrowedRow()), other("other"))
  print("-- nested done")
}
// CHECK-LABEL: -- nested
// CHECK-NEXT: row: begin
// CHECK-NEXT: passBorrow: begin
// CHECK-NEXT: showResource row 7
// CHECK-NEXT: passBorrow: end
// CHECK-NEXT: row: end
// CHECK-NEXT: forwardRow: begin
// CHECK-NEXT: row: begin
// CHECK-NEXT: showResource row 8
// CHECK-NEXT: row: end
// CHECK-NEXT: forwardRow: end
// CHECK-NEXT: other
// CHECK-NEXT: row: begin
// CHECK-NEXT: passBorrow: begin
// CHECK-NEXT: showResource row 1
// CHECK-NEXT: passBorrow: end
// CHECK-NEXT: row: end
// CHECK-NEXT: -- nested done
// CHECK-NEXT: deinit row

@inline(never)
func testTemporaries() {
  print("-- temporaries")
  // A temporary base lives until its coroutine resumes. The copied yield
  // outlives it.
  show(Store("temporary base").borrowed(), 1)
  // A temporary argument lives until the coroutine that borrows it resumes.
  showResource(passBorrow(VResource("temporary argument")), 2)
  // A temporary yielded by the callee lives until the callee resumes.
  show(yieldTemporary(), 3)
  print("-- temporaries done")
}
// CHECK-LABEL: -- temporaries
// CHECK-NEXT: borrowed: begin
// CHECK-NEXT: borrowed: end
// CHECK-NEXT: show temporary base 1
// CHECK-NEXT: deinit temporary base
// CHECK-NEXT: passBorrow: begin
// CHECK-NEXT: showResource temporary argument 2
// CHECK-NEXT: passBorrow: end
// CHECK-NEXT: deinit temporary argument
// CHECK-NEXT: temporary: begin
// CHECK-NEXT: temporary: end
// CHECK-NEXT: show yielded 3
// CHECK-NEXT: deinit yielded
// CHECK-NEXT: -- temporaries done

@inline(never)
func testTrivialGeneric() {
  print("-- trivial generic")
  // A trivial T is yielded at an address, which is loaded before the
  // coroutine resumes.
  let b = VBox(value: 7)
  showValue(b.borrowed())
  showValue(b.owned())
  print("-- trivial generic done")
}
// CHECK-LABEL: -- trivial generic
// CHECK-NEXT: box borrowed: begin
// CHECK-NEXT: box borrowed: end
// CHECK-NEXT: showValue 7
// CHECK-NEXT: box owned: begin
// CHECK-NEXT: box owned: end
// CHECK-NEXT: showValue 7
// CHECK-NEXT: -- trivial generic done

testOwned()
testBorrowed()
testNoncopyable()
testGeneric()
testNested()
testTemporaries()
testTrivialGeneric()
print("done")
// CHECK-NEXT: done
