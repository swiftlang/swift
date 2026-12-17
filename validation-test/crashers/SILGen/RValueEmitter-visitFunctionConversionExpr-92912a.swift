// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"(anonymous namespace)::RValueEmitter::visitFunctionConversionExpr(swift::FunctionConversionExpr*, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (ty1->withExtInfo(ty1->getExtInfo().withSendable(false)) ->isEqual(ty2->withExtInfo(ty2->getExtInfo().withSendable(false)))), function emitCFunctionPointer","signatureNext":"Lowering::SILGenFunction::emitRValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
@MainActor public func a(b: Int) -> Int {
  b
}
public func d(e: @convention(c) (Int) -> Int = a) {
}
