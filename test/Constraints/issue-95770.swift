// RUN: %target-typecheck-verify-swift

// https://github.com/swiftlang/swift/issues/95770
func make<T>(_: T) -> Int { 0 } // expected-note 2 {{found this candidate}}
func make<each T>(_: (repeat each T)) -> Int { 0 } // expected-note 2 {{found this candidate}}

func check(_: some Equatable) {}
func check(_: some CustomStringConvertible) {}

// Both calls are ambiguous even though each overload set has a single
// function type after substitution. Diagnose the inner call.
check(make(1)) // expected-error {{ambiguous use of 'make'}}
check(make(())) // expected-error {{ambiguous use of 'make'}}

// Prefer the outer call when its overloads have different types.
func use(_: Int, _: (Int) -> Void) {} // expected-note {{found this candidate}}
func use(_: Int, _: (String) -> Void) {} // expected-note {{found this candidate}}
use(make(1)) { _ in } // expected-error {{ambiguous use of 'use'}}
