// RUN: %target-typecheck-verify-swift -language-mode 5 -verify-additional-prefix swift5-
// RUN: %target-typecheck-verify-swift -language-mode 6 -verify-additional-prefix swift6-

enum Hey {
  case listen
}

func test() {
  switch Hey.listen {
  case nil:
    // expected-swift5-warning@-1 {{type 'Hey' is not optional, value can never be nil}}
    // expected-swift6-error@-2 {{type 'Hey' is not optional, value can never be nil}}
    break
  default:
    break
  }
}

struct Nilable: ExpressibleByNilLiteral {
  init(nilLiteral: ()) {}
}

func testNil() {
  // N.B. A deeply confusing case as no conversion is performed on the `nil`
  // literal. Instead, the match subject is converted to `Nilable?` and compared
  // using ~=.
  switch Nilable(nilLiteral: ()) {
  case nil:
    // expected-swift5-warning@-1 {{type 'Nilable' is not optional, value can never be nil}}
    // expected-swift6-error@-2 {{type 'Nilable' is not optional, value can never be nil}}
    break
  default:
    break
  }
}

func testUnresolvedSubject() {
  switch missing { // expected-error {{cannot find 'missing' in scope}}
  case nil:
    break
  default:
    break
  }
}
