// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"emitBackDeployForwardApplyAndReturnOrThrow(swift::Lowering::SILGenFunction&, swift::AbstractFunctionDecl*, swift::SILLocation, swift::SILDeclRef, llvm::SmallVector<swift::SILValue, 8u>&)","signatureAssert":"Assertion failed: (classDecl->isFinal() || AFD->isFinal() || AFD->hasForcedStaticDispatch()), function emitBackDeployForwardApplyAndReturnOrThrow","signatureNext":"Lowering::SILGenFunction::emitBackDeploymentThunk"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
// REQUIRES: OS=macosx
public
  actor a
{
  @backDeployed(before: macOS 16.0) public func b() {
  }
}
