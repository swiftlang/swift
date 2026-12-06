// RUN: %target-typecheck-verify-swift -swift-version 5 -verify-ignore-unrelated

// The constraint solver must not form Set<T> or Dictionary<T, V> when T does
// not conform to Hashable. These expressions type-checked with types such as
// Set<Any> or [Base: Int], and SILGen aborted on the invalid conformance in
// the substitution map of _setUpCast() or _dictionaryUpCast(). Swift 6.4
// emits the same errors.

class Base {}

final class Derived1: Base, Hashable {
  static func == (lhs: Derived1, rhs: Derived1) -> Bool { lhs === rhs }
  func hash(into hasher: inout Hasher) {}
}

final class Derived2: Base, Hashable {
  static func == (lhs: Derived2, rhs: Derived2) -> Bool { lhs === rhs }
  func hash(into hasher: inout Hasher) {}
}

// The element type binding of the generic argument of Array.init(_:).
func elementTypeBinding(_ s: Set<String>, _ i: Set<Int>) {
  let _: [Any] = .init(s)
  // expected-error@-1 {{no exact matches in call to initializer}}
  let _: [Any?] = .init(i)
  // expected-error@-1 {{no exact matches in call to initializer}}
}

// The type join of two Set types.
func setJoin(_ c: Bool, _ i: Set<Int>, _ s: Set<String>,
             _ d1: Set<Derived1>, _ d2: Set<Derived2>) {
  let a = [i, s]
  // expected-error@-1 {{heterogeneous collection literal could only be inferred to '[Any]'; add explicit type annotation if this is intentional}}
  _ = a

  let b = [d1, d2]
  // expected-error@-1 {{heterogeneous collection literal could only be inferred to '[Any]'; add explicit type annotation if this is intentional}}
  _ = b

  // FIXME: Diagnose the type mismatch.
  _ = c ? i : s
  // expected-error@-1 {{failed to produce diagnostic for expression}}
}

// The type join of two Dictionary types.
func dictionaryJoin(_ c: Bool, _ i: [Int: Int], _ s: [String: Int],
                    _ d1: [Derived1: Int], _ d2: [Derived2: Int]) {
  let a = [i, s]
  // expected-error@-1 {{heterogeneous collection literal could only be inferred to '[Any]'; add explicit type annotation if this is intentional}}
  _ = a

  let b = [d1, d2]
  // expected-error@-1 {{heterogeneous collection literal could only be inferred to '[Any]'; add explicit type annotation if this is intentional}}
  _ = b

  // FIXME: Diagnose the type mismatch.
  _ = c ? d1 : d2
  // expected-error@-1 {{failed to produce diagnostic for expression}}
}

// Dictionary values do not need to conform to Hashable.
func dictionaryValueJoin(_ c: Bool, _ d1: [Int: Derived1],
                         _ d2: [Int: Derived2]) -> [Int: Base] {
  let d = c ? d1 : d2
  return d
}
