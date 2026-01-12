// rdar://186306192
// RUN: %target-typecheck-verify-swift

struct FileType: Hashable {}

func small(_: [String: FileType]?) {}

func test(d: [String: String], b: Bool) {
  small(b ? nil : d)
  // expected-error@-1 {{result values in '? :' expression have mismatching types '[String : String]' and '[String : FileType]'}}
  // expected-note@-2 {{arguments to generic parameter 'Value' ('String' and 'FileType') are expected to be equal}}
}

func g() -> [Substring] { [] }

func h(_ x: [String]?) {}

func testArgument() {
  h(try? g())
  // expected-error@-1 {{cannot convert value of type '[Substring]' to specified type '[String]'}}
  // expected-note@-2 {{arguments to generic parameter 'Element' ('Substring' and 'String') are expected to be equal}}
}

func testAssignment() {
  var x: [String]? = nil
  x = try? g()
  // expected-error@-1 {{cannot convert value of type '[Substring]' to specified type '[String]'}}
  // expected-note@-2 {{arguments to generic parameter 'Element' ('Substring' and 'String') are expected to be equal}}
  _ = x
}
