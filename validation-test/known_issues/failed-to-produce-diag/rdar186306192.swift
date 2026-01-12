// rdar://186306192
// RUN: %target-typecheck-verify-swift

func g() -> [Substring] { [] }

func h(_ x: [String]?) {}

func testArgument() {
  h(try? g()) // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
}

func testAssignment() {
  var x: [String]? = nil
  x = try? g() // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
  _ = x
}
