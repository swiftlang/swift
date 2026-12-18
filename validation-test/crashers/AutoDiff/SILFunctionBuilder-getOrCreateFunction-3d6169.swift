// {"kind":"emit-sil","signature":"swift::SILFunctionBuilder::getOrCreateFunction(swift::SILLocation, llvm::StringRef, swift::SILLinkage, swift::CanTypeWrapper<swift::SILFunctionType>, swift::ActorIsolation, swift::IsBare_t, swift::IsTransparent_t, swift::SerializedKind_t, swift::IsDynamicallyReplaceable_t, swift::IsDistributed_t, swift::IsRuntimeAccessible_t, swift::ProfileCounter, swift::IsThunk_t, swift::SubclassScope)","signatureAssert":"Assertion failed: (fn->getLoweredFunctionType() == type), function getOrCreateFunction","signatureNext":"SILFunctionBuilder::getOrCreateSharedFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null %s
// REQUIRES: OS=macosx
import _Differentiation
@differentiable()
func a<b: Differentiable>(_: b) -> (b, b) {
}
@differentiable()
func c<b: Differentiable>(_: b) -> (b, b) {
}
@differentiable()
func d<g: Differentiable>(e: g) -> g {
  a(e).0
}
@differentiable()
func f<g: Differentiable & Equatable>(e: g) -> g {
  c(e).0
}
