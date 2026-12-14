// {"kind":"emit-sil","original":"7e8f27bd","signature":"(anonymous namespace)::RValueEmitter::visitCurrentContextIsolationExpr(swift::CurrentContextIsolationExpr*, swift::Lowering::SGFContext)","signatureNext":"Lowering::SILGenFunction::emitRValueAsSingleValue"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
func a<b>(_: b) {
  var c: Int {
    a(
      #isolation)
    c
  }
}
