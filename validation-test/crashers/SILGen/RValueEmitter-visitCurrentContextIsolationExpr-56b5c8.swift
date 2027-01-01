// {"kind":"emit-silgen","original":"9d5e23e6","signature":"(anonymous namespace)::RValueEmitter::visitCurrentContextIsolationExpr(swift::CurrentContextIsolationExpr*, swift::Lowering::SGFContext)","signatureNext":"Lowering::SILGenFunction::emitRValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
func a<b, c>(d: b, f: c) {
  var e: Int {
    #isolation
  }
}
