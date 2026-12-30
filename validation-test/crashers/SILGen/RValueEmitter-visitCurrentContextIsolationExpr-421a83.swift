// {"kind":"emit-silgen","original":"58d2987c","signature":"(anonymous namespace)::RValueEmitter::visitCurrentContextIsolationExpr(swift::CurrentContextIsolationExpr*, swift::Lowering::SGFContext)","signatureNext":"Lowering::SILGenFunction::emitExprInto"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
func a<b>(c: b, g: [Int]) {
  var d: Int {
    for e in g {
      let f =
        #isolation
    }
  }
}
