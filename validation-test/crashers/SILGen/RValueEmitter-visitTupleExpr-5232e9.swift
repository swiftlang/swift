// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","original":"6710f7c6","signature":"(anonymous namespace)::RValueEmitter::visitTupleExpr(swift::TupleExpr*, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (!E->getType()->hasLValueType() && \"l-values must be emitted with emitLValue\"), function emitRValue","signatureNext":"Lowering::SILGenFunction::emitRValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
struct a<b> {
  var c: String
  subscript(d: Int, e: String) -> Int {
  }
}
func f<i>(j: inout a<i>) -> (Int, String) {
  let g = \a<i>.c
  let h = \a<i>[1, ""]
  return (j[keyPath: h], j[keyPath: g])
}
