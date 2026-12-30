// {"kind":"emit-silgen","original":"eff0be4f","signature":"(anonymous namespace)::RValueEmitter::visitRebindSelfInConstructorExpr(swift::RebindSelfInConstructorExpr*, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (otherCtor->isFailable() && otherCtor->hasThrows()), function visitRebindSelfInConstructorExpr","signatureNext":"Lowering::SILGenFunction::emitIgnoredExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
extension Optional {
  init?() {
    try? self.init()
  }
}
