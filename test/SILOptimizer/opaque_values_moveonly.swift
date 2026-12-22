// RUN: %target-swift-frontend -enable-sil-opaque-values -sil-verify-all -emit-sil -verify %s

// SILGen emits the `consume q` operator on a `let` binding of a generic
// `~Copyable` type as an SSA chain:
//
//     %loaded = load [copy] %q_storage
//     %moved  = move_value [allows_diagnostics] %loaded
//     %mark   = mark_unresolved_non_copyable_value [consumable_and_assignable]
//                                                  %moved

struct U<T>: ~Copyable {
  var x: T
}

func test<T>(_ a: T) {
  let q = U<T>(x: a)
  _ = consume q
}

// SILGen emits `borrowing` self of a copyable type as a marked +1 copy:
//
//     %wrap = copyable_to_moveonlywrapper [guaranteed] %self
//     %copy = copy_value %wrap
//     %mark = mark_unresolved_non_copyable_value [no_consume_or_assign] %copy
//     ... uses ...
//     destroy_value %mark

struct Loaner<T> {
  let value: T
  var property: T { borrowing get { value } }
  borrowing func method() -> T { value }
}

// A `borrowing` non-`Copyable` parameter gets the same marked copy without the
// wrapper. A closure capturing it copies the mark.

protocol P: ~Copyable {}

func check(_ x: borrowing any P & ~Copyable) -> Bool { true }
func checkGeneric<T: ~Copyable>(_ x: borrowing T) -> Bool { true }

func viaClosure(_ c: () -> Bool) -> Bool { c() }
func viaAutoclosure(_ c: @autoclosure () -> Bool) -> Bool { c() }

func existentialClosure(_ x: borrowing any P & ~Copyable) -> Bool {
  viaClosure { check(x) }
}

func existentialAutoclosure(_ x: borrowing any P & ~Copyable) -> Bool {
  viaAutoclosure(check(x))
}

func existentialAnd(_ x: borrowing any P & ~Copyable) -> Bool {
  check(x) && check(x)
}

func genericClosure<T: ~Copyable>(_ x: borrowing T) -> Bool {
  viaClosure { checkGeneric(x) }
}

struct Wrapper<T>: ~Copyable {
  var value: T

  func selfClosure() -> Bool {
    viaClosure { checkGeneric(self) }
  }
}

struct NC: ~Copyable {
  var x: Int = 0
}

final class Holder {
  var inner: NC
  init(i: consuming NC) { self.inner = i }
}

func borrowMe<T: ~Copyable>(_ n: borrowing T) {}

func caller(_ h: Holder) {
  borrowMe(h.inner)
}

// A generic `~Copyable` `let` captured by a closure is an object under opaque
// values. The closure may borrow it but not consume it.

func take<T: ~Copyable>(_ n: consuming T) -> Bool { true }

func readInClosure<T: ~Copyable>(_ a: consuming T) -> Bool {
  let n: T
  n = a
  return { checkGeneric(n) }()
}

func readInDefer<T: ~Copyable>(_ a: consuming T) {
  let n: T
  defer { _ = checkGeneric(n) }
  n = a
}

func consumeInAutoclosure<T: ~Copyable>(_ a: consuming T, _ c: Bool) -> Bool {
  let n: T // expected-error {{non-'Copyable' 'n' cannot be consumed when captured by an escaping closure or borrowed by a non-'Escapable' type}}
  n = a
  return c && take(n) // expected-note {{consumed here}}
}

func consumeInClosure<T: ~Copyable>(_ a: consuming T) -> Bool {
  let n: T // expected-error {{non-'Copyable' 'n' cannot be consumed when captured by an escaping closure or borrowed by a non-'Escapable' type}}
  n = a
  return { take(n) }() // expected-note {{consumed here}}
}

// A captured `var` stays in memory under opaque values and is borrowed and
// consumed in place.

func run(_ f: () -> ()) { f() }

func borrowVarInClosure<T: ~Copyable>(_ a: consuming T, _ make: () -> T) {
  var x = a
  x = make()
  run { _ = checkGeneric(x) }
  _ = take(x)
}

func consumeVarInClosure<T: ~Copyable>(_ a: consuming T, _ make: () -> T) {
  var x = a
  run {
    _ = take(x)
    x = make()
  }
  _ = checkGeneric(x)
}

// This is the standard library's `swap`. It consumes `temp` out of one `inout`
// parameter and reinitializes both parameters, and it must compile with opaque
// values.

func swapThroughTemporary<T: ~Copyable>(_ a: inout T, _ b: inout T) {
  let temp = consume a
  a = consume b
  b = consume temp
}
