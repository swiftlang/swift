// A `@derivative` function in a member list that has not been built is still
// found when differentiating its original function.
//
// The original is an operator, so using it does not look into the extension
// that registers its derivative, and that extension contains no operator, so
// building the operator lookup cache does not build its members either.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-sil -o /dev/null -enable-experimental-feature ParserASTGen -primary-file %t/use.swift %t/derivatives.swift

// REQUIRES: differentiable_programming
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_ParserASTGen

//--- derivatives.swift
import _Differentiation

extension Float {
  @derivative(of: +++)
  static func vjpPlus(_ lhs: Float, _ rhs: Float)
    -> (value: Float, pullback: (Float) -> (Float, Float))
  {
    (lhs +++ rhs, { ($0, $0) })
  }
}

//--- use.swift
import _Differentiation

infix operator +++

extension Float {
  // No body, so differentiating it needs the registered derivative.
  @_silgen_name("opaque_plus")
  static func +++ (lhs: Float, rhs: Float) -> Float
}

func use() -> Float {
  gradient(at: 1) { x in x +++ x }
}
