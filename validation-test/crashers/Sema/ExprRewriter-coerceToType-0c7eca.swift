// {"kind":"typecheck","extraArgs":["-solver-disable-diagnose-valid-salvage"],"signature":"(anonymous namespace)::ExprRewriter::coerceToType(swift::Expr*, swift::Type, swift::constraints::ConstraintLocatorBuilder)","signatureNext":"ExprRewriter::finishArrayExpr"}
// RUN: not --crash %target-swift-frontend -typecheck -solver-disable-diagnose-valid-salvage %s
protocol b: Hashable {
  associatedtype c: d
}
protocol
  d
{
  associatedtype c: e
}
protocol e: Hashable
  protocol f: b
    struct g: f
      struct h<
        i: b
      {
        l: [Set<i>]
        var j: [Set<i.c.c>]
      }
      func k(a: g) {
        h(l: [[a]],
        j
        : [Set( ""
