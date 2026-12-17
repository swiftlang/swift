// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"(anonymous namespace)::RValueEmitter::visitTypeExpr(swift::TypeExpr*, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (E->getType()->is<AnyMetatypeType>() && \"TypeExpr must have metatype type\"), function visitTypeExpr","signatureNext":"Lowering::SILGenFunction::emitRValueAsSingleValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
@frozen public struct a {
  public var b: Int = a()
}
