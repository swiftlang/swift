// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitRValue(swift::Expr*, swift::Lowering::SGFContext)","signatureNext":"Lowering::SILGenFunction::emitReturnExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
@frozen public struct a {
  public let b = .c
}
