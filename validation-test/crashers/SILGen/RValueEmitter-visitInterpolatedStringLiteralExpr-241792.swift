// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"(anonymous namespace)::RValueEmitter::visitInterpolatedStringLiteralExpr(swift::InterpolatedStringLiteralExpr*, swift::Lowering::SGFContext)","signatureNext":"Lowering::SILGenFunction::emitExprInto"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public struct a {
  @section("__DATA,__x") public static let b = "x y\()"
}
