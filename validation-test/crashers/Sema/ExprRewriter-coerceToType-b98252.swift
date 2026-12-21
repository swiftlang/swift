// {"kind":"typecheck","original":"7a04dae1","signature":"(anonymous namespace)::ExprRewriter::coerceToType(swift::Expr*, swift::Type, swift::constraints::ConstraintLocatorBuilder)","signatureNext":"ExprRewriter::visitAnyTryExpr"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
}
extension Int: a
  extension Array: a where Element: a {
    typealias b = [Element.b]
    func c<d: a>(_: d ) -> d.b
    struct e<d {
      h: d;  init(f: d
    }
    func i() {
    var j = e(f : [ 3 let g try c(j.h
