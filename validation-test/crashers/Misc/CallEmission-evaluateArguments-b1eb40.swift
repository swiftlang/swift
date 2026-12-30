// {"frontendArgs":["-emit-silgen","-enable-experimental-concurrency","-enable-upcoming-feature","NonisolatedNonsendingByDefault"],"kind":"custom","signature":"swift::Lowering::CallEmission::evaluateArguments(swift::Lowering::AbstractionPattern, swift::CanTypeWrapper<swift::SILFunctionType>, llvm::ArrayRef<swift::LifetimeDependenceInfo>, swift::ForeignInfo const&)","signatureAssert":"Assertion failed: (SGF.ExpectedExecutor.isNecessary()), function evaluateArguments","signatureNext":"Lowering::CallEmission::applyNormalCall"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-concurrency -enable-upcoming-feature NonisolatedNonsendingByDefault %s
// REQUIRES: swift_feature_NonisolatedNonsendingByDefault
func f(_: () async -> Void) reasync {
}
func g(_ x: () -> Void) {
  f(x)
}
