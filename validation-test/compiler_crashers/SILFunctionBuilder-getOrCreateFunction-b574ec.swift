// {"kind":"emit-sil","signature":"swift::SILFunctionBuilder::getOrCreateFunction(swift::SILLocation, llvm::StringRef, swift::SILLinkage, swift::CanTypeWrapper<swift::SILFunctionType>, swift::ActorIsolation, swift::IsBare_t, swift::IsTransparent_t, swift::SerializedKind_t, swift::IsDynamicallyReplaceable_t, swift::IsDistributed_t, swift::IsRuntimeAccessible_t, swift::ProfileCounter, swift::IsThunk_t, swift::SubclassScope)","signatureAssert":"Assertion failed: (fn->getLoweredFunctionType() == type), function getOrCreateFunction","signatureNext":"SILFunctionBuilder::getOrCreateSharedFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
struct a: Differentiable {
}
@differentiable()
func b(_: a) -> (Float, Double) {
}
@differentiable()
func c(d: a) -> Float {
  b(d).0
}
@differentiable()
func e(d: a) -> Double {
  b(d).1
}
