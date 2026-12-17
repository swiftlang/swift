// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILWitnessTable const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public struct a {
  public struct b: Executor {
  }
}
