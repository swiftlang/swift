// rdar://186306192
// RUN: %target-typecheck-verify-swift

struct FileType: Hashable {}

func small(_: [String: FileType]?) {}

func test(d: [String: String], b: Bool) {
  small(b ? nil : d)
  // expected-error@-1 {{failed to produce diagnostic for expression; please submit a bug report}}
}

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
