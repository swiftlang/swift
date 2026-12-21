// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitApplyAllocatingInitializer(swift::SILLocation, swift::ConcreteDeclRef, swift::Lowering::PreparedArguments&&, swift::Type, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (init), function emitApplyAllocatingInitializer","signatureNext":"Lowering::SILGenFunction::emitLiteral"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
@frozen public struct i {
  public var j: Int = nil
}
