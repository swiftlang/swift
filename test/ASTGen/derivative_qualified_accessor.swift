// RUN: %target-typecheck-verify-swift -enable-experimental-feature ParserASTGen

// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: differentiable_programming

// ASTGen accepts a type-qualified accessor in '@derivative(of:)', such as
// `Inner.name.set`, and resolves it to the accessor. The C++ parser rejects it
// because it backtracks over the whole base type when it sees the accessor
// label (see the FIXME in `parseBaseTypeForQualifiedDeclName`), so this is an
// accepted difference between the parsers; see
// test/AutoDiff/Parse/derivative_attr_parse.swift.

import _Differentiation

struct Inner: Differentiable {
  var name: Float {
    get { 0 }
    set {}
  }
}

extension Inner {
  @derivative(of: Inner.name.set) // expected-note {{other attribute declared here}}
  mutating func vjpSetName(_ newValue: Float) -> (value: (), pullback: (inout TangentVector) -> Float) {
    fatalError()
  }

  @derivative(of: Inner.name.get)
  func vjpGetName() -> (value: Float, pullback: (Float) -> TangentVector) {
    fatalError()
  }

  // The qualified and unqualified spellings name the same accessor.
  @derivative(of: name.set) // expected-error {{a derivative already exists for setter for 'name'}}
  mutating func vjpSetNameAgain(_ newValue: Float) -> (value: (), pullback: (inout TangentVector) -> Float) {
    fatalError()
  }
}
