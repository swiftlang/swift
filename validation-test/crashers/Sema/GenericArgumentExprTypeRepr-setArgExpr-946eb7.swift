// {"extraArgs":["-enable-experimental-feature","LiteralExpressions"],"kind":"typecheck","signature":"swift::GenericArgumentExprTypeRepr::setArgExpr(swift::Expr*)","signatureAssert":"Assertion failed: (!resolvedExpr || resolvedExpr == E), function setArgExpr","signatureNext":"TypeResolver::resolveGenericArgumentExprTypeRepr"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature LiteralExpressions %s
// REQUIRES: swift_feature_LiteralExpressions
struct V<let N: Int> {
}
func f(_: V<(1 + 1)>) {
}
func + (_: V<(0 + 1.5)>, _: some Any) {
}
