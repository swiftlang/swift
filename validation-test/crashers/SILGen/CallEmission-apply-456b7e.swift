// {"kind":"emit-silgen","signature":"(anonymous namespace)::CallEmission::apply(swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (allResults.empty() && \"didn't consume all results!\"), function ~ResultPlanBuilder","signatureNext":"Lowering::SILGenFunction::emitApplyExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
enum a<b>: ~Copyable {
  case c(b)
}
func d(e: consuming a<() -> Void>) {
  switch consume e {
  case .c(let f):
    f()
  }
}
