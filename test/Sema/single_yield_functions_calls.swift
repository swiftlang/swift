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
