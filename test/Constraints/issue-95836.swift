// RUN: %target-typecheck-verify-swift

// https://github.com/swiftlang/swift/issues/95836
protocol P {}
enum State: P, Equatable { case ended }
struct Foo { var bar: Int }

func eq<T: Equatable>(_ a: T, _ b: T) {}
func check<T: P>(_ n: Int = 0, a: T, b: T) {}
func compare<T: Equatable>(_ a: @autoclosure () -> T, _ b: @autoclosure () -> T) {}
func independent<T: P, U: P>(_ a: T, _ b: U) {}

func test(_ f: Foo) {
  eq(unresolvedSymbol, .ended) // expected-error {{cannot find 'unresolvedSymbol' in scope}}
  eq(f.missing, .ended) // expected-error {{value of type 'Foo' has no member 'missing'}}
  check(a: (.ended), b: f.missing) // expected-error {{value of type 'Foo' has no member 'missing'}}
  compare(f.missing, .ended) // expected-error {{value of type 'Foo' has no member 'missing'}}

  // Keep independent errors and diagnostics on concrete types.
  independent(f.missing, .ended) // expected-error {{value of type 'Foo' has no member 'missing'}} expected-error {{type 'P' has no member 'ended'}}
  eq(State.ended, .bogus) // expected-error {{type 'State' has no member 'bogus'}}
  eq(f.missing, State.bogus) // expected-error {{value of type 'Foo' has no member 'missing'}} expected-error {{type 'State' has no member 'bogus'}}
  eq(State.ended, .ended)
}
