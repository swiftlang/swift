// {"frontendArgs":["-emit-silgen","-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"custom","signature":"swift::Lowering::SILGenFunction::emitApplyAllocatingInitializer(swift::SILLocation, swift::ConcreteDeclRef, swift::Lowering::PreparedArguments&&, swift::Type, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (init), function emitApplyAllocatingInitializer","signatureNext":"Lowering::SILGenFunction::emitLiteral"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-library-evolution -experimental-lazy-typecheck %s
struct S {
  var v: some Int = 0
}
