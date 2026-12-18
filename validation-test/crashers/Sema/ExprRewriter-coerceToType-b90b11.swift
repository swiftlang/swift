// {"kind":"typecheck","original":"2a63da9d","signature":"(anonymous namespace)::ExprRewriter::coerceToType(swift::Expr*, swift::Type, swift::constraints::ConstraintLocatorBuilder)","signatureNext":"ExprRewriter::buildSubscript"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a {
  var b: a
  func c<e>(d: WritableKeyPath<a, e>) {
    (&b)[keyPath: d]
  }
}
