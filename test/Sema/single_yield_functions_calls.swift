// RUN: %target-typecheck-verify-swift -enable-experimental-feature SingleYieldFunctions -enable-experimental-feature Lifetimes -dump-ast | %FileCheck %s

// REQUIRES: swift_feature_SingleYieldFunctions
// REQUIRES: swift_feature_Lifetimes

struct Counter {
  var value = 0
  func owned() -> yield Int { yield value }
  func borrowed() -> yield borrow Int { yield value }
  static func make() -> yield Counter { yield Counter() }
}

func show(_ x: Int) {}

func testCopyable() {
  var c = Counter()
  var x = c.owned()
  x += 1
  let y: Int = c.borrowed()
  show(c.borrowed())
  _ = Counter.make().value
  let s: String = c.owned() // expected-error {{cannot convert value of type 'Int' to specified type 'String'}}
  _ = (x, y, s)
}

struct Row: ~Copyable {
  var name: String
  var count: Int
}

struct Table: ~Copyable {
  var storage: Row

  borrowing func row(named name: String) -> yield borrow Row { yield storage }
}

func useRow(_ r: borrowing Row) {}

func testNoncopyable(_ t: inout Table) {
  print(t.row(named: "widgets").count)
  useRow(t.row(named: "widgets"))
}

struct Box<T> {
  var value: T
  func owned() -> yield T { yield value }
  func borrowed() -> yield borrow T { yield value }
}

func identity<T>(_ t: T) -> yield T { yield t }

func testGeneric() {
  var b = Box(value: 1)
  let x: Int = b.owned()
  show(b.borrowed())
  show(identity(3))
  let s: String = identity("a")
  let bad: String = b.owned() // expected-error {{cannot convert value of type 'Int' to specified type 'String'}}
  _ = (x, s, bad)
}

func testGenericContext<T>(_ b: inout Box<T>, _ t: T) -> T {
  return b.owned()
}

struct NCBox<T: ~Copyable>: ~Copyable {
  var value: T
  borrowing func read() -> yield borrow T { yield value }
}

func testGenericNoncopyable(_ b: inout NCBox<Row>) {
  useRow(b.read())
}

protocol Shape {
  var area: Int { get }
}

extension Shape {
  func measured() -> yield Int { yield area }
  func copied() -> yield Self { yield self }
}

struct Square: Shape {
  var area: Int
}

func testProtocolExtension(_ s: Square, _ e: any Shape) {
  show(s.measured())
  show(e.measured())
  let c: Square = s.copied()
  let ec: any Shape = e.copied()
  _ = (c, ec)
}

struct View: ~Escapable {
  var count: Int
  @_lifetime(immortal) init() { count = 0 }
}

struct ViewStorage {
  var a: [Int]
  func view() -> yield View { yield View() }
}

func useView(_ v: borrowing View) {}
func yieldsGeneric<T: ~Escapable>(_ t: borrowing T) -> yield borrow T { yield t }

func testNonEscapable(_ s: inout ViewStorage, _ v: borrowing View) {
  useView(s.view())
  show(s.view().count)
  useView(yieldsGeneric(v))
  let _: String = s.view().count // expected-error {{cannot convert value of type 'Int' to specified type 'String'}}
}

struct Overloads {
  var value = 0
  func peek(_ i: Int) -> yield borrow Int { yield value }
  func peek(_ s: String) -> yield borrow Int { yield value }

  func pick(_ i: Int) -> yield borrow Int { yield value } // expected-note {{found this candidate}}
  func pick(_ i: Int?) -> Int { value }
  func pick(_ i: Int) -> Int { value } // expected-note {{found this candidate}}
}

func testOverloads(_ o: Overloads) {
  let x: Int = o.peek(0)
  show(o.peek("a"))
  let y: Int = o.pick(0) // expected-error {{ambiguous use of 'pick'}}
  _ = (x, y)
}

struct BetterMatch {
  var value = 0
  func pick(_ i: Int) -> yield borrow Int { yield value }
  func pick(_ i: Int?) -> Int { value }
}

func testBetterMatch(_ m: BetterMatch) {
  // CHECK: (declref_expr type="(BetterMatch) -> @yield_once (Int) yields (Int) -> ()" location={{.*}}single_yield_functions_calls.swift:[[@LINE+1]]:18
  let y: Int = m.pick(0)
  _ = y
}

struct Shelves {
  var rows: [[String]] = [[]]
  var total = 0
  mutating func row(_ i: Int) -> yield inout [String] { yield &rows[i] }
  mutating func count() -> yield inout Int { yield &total }
  func peek() -> yield borrow Int { yield total }
}

struct Store {
  var shelves = Shelves()
  mutating func shelf() -> yield inout Shelves { yield &shelves }
}

func element(_ a: inout [Int], at i: Int) -> yield inout Int { yield &a[i] }
func element(_ a: inout [String], at i: Int) -> yield inout String { yield &a[i] }
func modifyInt(_ x: inout Int) {}

// A call that yields `inout` is an lvalue.
func testInOutYields(_ s: inout Shelves, _ store: inout Store, _ a: inout [Int],
                     _ b: inout [Int], _ names: inout [String]) {
  // CHECK: (call_expr type="@lvalue Int" location={{.*}}single_yield_functions_calls.swift:[[@LINE+1]]:{{[0-9]+}}
  element(&a, at: 0) = 42
  element(&names, at: 0) = "pear"
  element(&a, at: 0) += 1
  s.count() -= 2
  s.row(0)[0] = "pear"
  s.row(0).append("kiwi")
  modifyInt(&element(&a, at: 0))
  swap(&element(&a, at: 0), &element(&b, at: 1))
  // CHECK: (call_expr type="@lvalue Shelves" location={{.*}}single_yield_functions_calls.swift:[[@LINE+1]]:{{[0-9]+}}
  store.shelf().count() = 1
  // CHECK: original_init=call_expr type="@lvalue Int" location={{.*}}single_yield_functions_calls.swift:[[@LINE+1]]:{{[0-9]+}}
  let v = element(&a, at: 0)
  show(s.count())
  _ = v
}

struct Grid {
  var cells = [0]
  mutating func cell(_ i: Int) -> yield inout Int { yield &cells[i] }
  mutating func cell(_ name: String) -> yield inout Int { yield &cells[0] }
}

struct Floor {
  var main = Grid()
  mutating func grid(_ i: Int) -> yield inout Grid { yield &main }
  mutating func grid(_ name: String) -> yield inout Grid { yield &main }
}

// Calls to overloads that yield the same `inout` type are lvalues too.
func testSameYieldOverloads(_ g: inout Grid, _ f: inout Floor) {
  g.cell(0) = 1
  modifyInt(&g.cell("a"))
  f.grid(0).cell(0) = 1
  modifyInt(&f.grid("a").cell(0))
}

struct Plain {
  func value(_ i: Int) -> Int { i }
  func value(_ s: String) -> String { s }
}

func testNotLValues(_ s: inout Shelves, _ p: Plain) {
  s.peek() = 1 // expected-error {{expression is not assignable: function call returns immutable value}}
  p.value(0) = 1 // expected-error {{expression is not assignable: function call returns immutable value}}
  p.value("a").append("b") // expected-error {{cannot use mutating member on immutable value: function call returns immutable value}}
  modifyInt(&p.value(0)) // expected-error {{cannot pass immutable value as inout argument: function call returns immutable value}}
}

// Subscript results stay lvalues, though no subscript yields `inout`.
func testSubscriptLValues(_ a: inout [Int]) {
  a[0..<1].sort()
}
