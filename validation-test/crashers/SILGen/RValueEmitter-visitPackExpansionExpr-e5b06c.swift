// {"extraArgs":["-enable-sil-opaque-values","-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","original":"4ebe80f6","signature":"(anonymous namespace)::RValueEmitter::visitPackExpansionExpr(swift::PackExpansionExpr*, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (init && init->canPerformPackExpansionInitialization() && \"cannot emit a PackExpansionExpr without an appropriate context\"), function visitPackExpansionExpr","signatureNext":"Lowering::SILGenFunction::emitRValueAsSingleValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values -enable-library-evolution -experimental-lazy-typecheck %s
enum a<each b> {
  case c(repeat each b)
}
func d<each b>(e: repeat each b) {
  a.c(repeat each e)
}
