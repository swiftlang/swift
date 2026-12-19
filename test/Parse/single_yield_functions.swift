// RUN: %target-typecheck-verify-swift -enable-experimental-feature SingleYieldFunctions -enable-experimental-feature Lifetimes
// RUN: not %target-swift-frontend -typecheck %s -enable-experimental-feature Lifetimes 2>&1 | %FileCheck %s --check-prefix=NOFLAG

// REQUIRES: swift_feature_SingleYieldFunctions
// REQUIRES: swift_feature_Lifetimes
// REQUIRES: concurrency

// NOFLAG: error: '-> yield' requires '-enable-experimental-feature SingleYieldFunctions'

class Klass {}

struct Wrapper {
  var k = Klass()

  func owned() -> yield Klass { yield Klass() }
  func borrowed() -> yield borrow Klass { yield k }
  mutating func mutable() -> yield inout Klass { yield &k }
  static func staticOwned() -> yield Klass { yield Klass() }

  mutating func needsAmpersand() -> yield inout Klass {
    yield k // expected-error {{yielding mutable value of type 'Klass' requires explicit '&'}}
  }
}

func globalOwned() -> yield Klass { yield Klass() }

func outer() {
  func localBorrowed() -> yield borrow Klass { yield Klass() }
}

// `yield` always starts a yield result, so a type named `yield` must be
// escaped with backticks.
struct yield {}
func returnsYieldType() -> `yield` { return `yield`() }
func missingYieldType() -> yield {} // expected-cparser-error {{expected type for function result}} expected-astgen-error {{expected yielded type in yield type}}
func takesMissingYieldType(_ f: () -> yield) {} // expected-cparser-error {{expected type for function result}} expected-astgen-error {{expected yielded type in yield type}}

struct Invalid {
  static func +(a: Invalid, b: Invalid) -> yield Klass { fatalError() } // expected-error {{operator functions cannot be single-yield functions}}
}

struct E: Error {}

func throwing() throws -> yield Klass { yield Klass() }
func typedThrowing() throws(E) -> yield Klass { yield Klass() } // expected-error {{single-yield functions throwing 'E' are not supported yet}}
func genericTypedThrowing<Failure: Error>(_ f: () throws(Failure) -> Void) throws(Failure) -> yield Klass { yield Klass() } // expected-error {{single-yield functions throwing 'Failure' are not supported yet}}
func anyErrorThrowing() throws(any Error) -> yield Klass { yield Klass() }
func neverThrowing() throws(Never) -> yield Klass { yield Klass() }
func rethrowing(_ f: () throws -> Void) rethrows -> yield Klass { yield Klass() }
func asyncYield() async -> yield Klass { yield Klass() } // expected-error {{single-yield functions cannot be 'async'}}
func asyncThrowing() async throws -> yield Klass { yield Klass() } // expected-error {{single-yield functions cannot be 'async'}}

typealias Pair = (Int, Int)

struct Tuples {
  var pair = (1, 2)
  var labeled = (a: 1, b: 2)
  var unit: Void = ()

  func ownedTuple() -> yield (Int, Int) { yield pair } // expected-error {{single-yield functions cannot yield a tuple}}
  func borrowTuple() -> yield borrow (Int, Int) { yield pair } // expected-error {{single-yield functions cannot yield a tuple}}
  mutating func inoutTuple() -> yield inout (Int, Int) { yield &pair } // expected-error {{single-yield functions cannot yield a tuple}}
  func labeledTuple() -> yield borrow (a: Int, b: Int) { yield labeled } // expected-error {{single-yield functions cannot yield a tuple}}
  func aliasedTuple() -> yield borrow Pair { yield pair } // expected-error {{single-yield functions cannot yield a tuple}}
  func void() -> yield borrow Void { yield unit } // expected-error {{single-yield functions cannot yield a tuple}}
  func parenthesized() -> yield borrow (Int) { yield pair.0 }
  // FIXME: swift-syntax reads 'yield' followed by '{', '[' or '(' as a
  // postfix expression even in a coroutine, where it starts a yield statement.
  func function() -> yield (Int) -> Int { yield { $0 } } // expected-astgen-error {{extra trailing closure passed in call}}
}

func takesFunction(_ f: () -> yield Klass) {} // expected-error {{single-yield function types are not yet supported}}

func constrained<T: Equatable>(_ t: T) -> yield Bool { yield t == t }

struct G<T> {
  var t: T
  // FIXME: swift-syntax reads 'yield' followed by '{', '[' or '(' as a
  // postfix expression even in a coroutine, where it starts a yield statement.
  func genericMethod<U>(_ u: U) -> yield [U] { yield [u] } // expected-astgen-error {{type 'yield' has no member 'subscript'}}
}

extension G where T == Int {
  func doubled() -> yield Int { yield t * 2 }
}

class C {
  var x = 0
  func nonFinal() -> yield Int { yield x }
  class func classMethod() -> yield Int { yield 0 }
  final func finalMethod() -> yield borrow Int { yield x }
  static func staticMethod() -> yield Int { yield 0 }
}

final class FC {
  var x = 0
  func method() -> yield borrow Int { yield x }
}

final class GenericFinalClass<T> {
  var t: T
  init(t: T) { self.t = t }
  func read() -> yield borrow T { yield t }
}

class GenericClass<T> {
  var t: T
  init(t: T) { self.t = t }
  func read() -> yield borrow T { yield t }
}

actor A {
  func method() -> yield Int { yield 0 }
}

struct Dynamic {
  dynamic func d() -> yield Int { yield 0 }
}

struct View: ~Escapable {
  var count: Int
  @_lifetime(immortal) init() { count = 0 }
}

func yieldsOwnedView(_ v: consuming View) -> yield View { yield v }
func yieldsBorrowedView(_ v: borrowing View) -> yield borrow View { yield v }
func yieldsViewOfArray(_ a: [Int]) -> yield View { yield View() }
@_lifetime(immortal) func yieldsImmortalView() -> yield View { yield View() }
func yieldsViewWithoutParam() -> yield View { yield View() } // expected-error {{a function with a non-'Escapable' result needs a parameter to depend on}} expected-note {{'@_lifetime(immortal)' can be used to indicate that values produced by this initializer have no lifetime dependencies}}

struct TrivialViewStorage {
  var x: Int
  func view() -> yield View { yield View() } // expected-error {{cannot infer lifetime dependence on a method because 'self' is BitwiseCopyable, specify '@_lifetime(borrow self)'}}
  @_lifetime(borrow self) func annotatedView() -> yield View { yield View() }
}

struct ViewHolder: ~Escapable {
  var view: View
  @_lifetime(copy self) func read() -> yield borrow View { yield view }
}

struct Overloads {
  var x = 0
  func h() -> Int { x }
  func h() -> yield String { yield "" }
}
