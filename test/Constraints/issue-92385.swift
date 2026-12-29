// rdar://187671494 (https://github.com/swiftlang/swift/issues/92385)
// RUN: %target-typecheck-verify-swift

func query<Result>(_ body: () -> Result) -> Result { body() }

func test() {
  let (a, b) = query { print(1) }
  // expected-error@-1 {{'()' is not convertible to '(_, _)', tuples have a different number of elements}}

  let (x, y) = query { (1, "two") }
  let _: Int = x
  let _: String = y
}

func annotated() {
  let (a, b): (Int, Int) = query { print(1) }
  // expected-error@-1 {{conflicting arguments to generic parameter 'Result'}}
  // expected-note@-2 {{generic parameter 'Result' inferred as '(Int, Int)' from context}}
  // expected-note@-3 {{generic parameter 'Result' inferred as '()' from closure return expression}}
}
