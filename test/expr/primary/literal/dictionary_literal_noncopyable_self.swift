// RUN: %target-typecheck-verify-swift
// RUN: %target-typecheck-verify-swift -enable-experimental-feature CollectionLiteralsWithOwnership

// REQUIRES: swift_feature_CollectionLiteralsWithOwnership

// ExpressibleByDictionaryLiteral supports noncopyable conforming types, while
// constraints and extensions that don't suppress Copyable still imply it.

struct Table: ~Copyable, ExpressibleByDictionaryLiteral {
  init(dictionaryLiteral elements: (String, Int)...) { }
}

func copyTwice<T: ExpressibleByDictionaryLiteral>(_ t: T) -> (T, T) { (t, t) }
// expected-note@-1 {{'where T: Copyable' is implicit here}}
func consume<T: ExpressibleByDictionaryLiteral & ~Copyable>(_ t: consuming T) { }

extension ExpressibleByDictionaryLiteral {
// expected-note@-1 {{'where Self: Copyable' is implicit here}}
  func copied() -> (Self, Self) { (self, self) }
}

extension ExpressibleByDictionaryLiteral where Self: ~Copyable {
  borrowing func borrowed() { }
}

func test() {
  let table: Table = ["a": 1, "b": 2]
  table.borrowed()
  _ = table.copied() // expected-error {{referencing instance method 'copied()' on 'ExpressibleByDictionaryLiteral' requires that 'Table' conform to 'Copyable'}}
  _ = copyTwice(table) // expected-error {{global function 'copyTwice' requires that 'Table' conform to 'Copyable'}}
  consume(table)

  let dict: [String: Int] = ["a": 1]
  _ = copyTwice(dict)
  _ = dict.copied()
}
