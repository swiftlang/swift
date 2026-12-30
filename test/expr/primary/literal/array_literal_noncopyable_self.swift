// RUN: %target-typecheck-verify-swift
// RUN: %target-typecheck-verify-swift -enable-experimental-feature CollectionLiteralsWithOwnership

// REQUIRES: swift_feature_CollectionLiteralsWithOwnership

// ExpressibleByArrayLiteral supports noncopyable conforming types, while
// constraints and extensions that don't suppress Copyable still imply it.

struct Bag: ~Copyable, ExpressibleByArrayLiteral {
  init(arrayLiteral elements: Int...) { }
}

func copyTwice<T: ExpressibleByArrayLiteral>(_ t: T) -> (T, T) { (t, t) }
// expected-note@-1 {{'where T: Copyable' is implicit here}}
func consume<T: ExpressibleByArrayLiteral & ~Copyable>(_ t: consuming T) { }

extension ExpressibleByArrayLiteral {
// expected-note@-1 {{'where Self: Copyable' is implicit here}}
  func copied() -> (Self, Self) { (self, self) }
}

extension ExpressibleByArrayLiteral where Self: ~Copyable {
  borrowing func borrowed() { }
}

func test() {
  let bag: Bag = [1, 2, 3]
  bag.borrowed()
  _ = bag.copied() // expected-error {{referencing instance method 'copied()' on 'ExpressibleByArrayLiteral' requires that 'Bag' conform to 'Copyable'}}
  _ = copyTwice(bag) // expected-error {{global function 'copyTwice' requires that 'Bag' conform to 'Copyable'}}
  consume(bag)

  let set: Set<Int> = [1, 2]
  _ = copyTwice(set)
  _ = set.copied()
}
