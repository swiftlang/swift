// {"kind":"emit-silgen","signature":"swift::SILFunction::SILFunction(swift::SILModule&, swift::SILLinkage, llvm::StringRef, swift::CanTypeWrapper<swift::SILFunctionType>, swift::ActorIsolation, swift::GenericEnvironment*, swift::IsBare_t, swift::IsTransparent_t, swift::SerializedKind_t, swift::ProfileCounter, swift::IsThunk_t, swift::SubclassScope, swift::Inline_t, swift::EffectsKind, swift::SILDebugScope const*, swift::IsDynamicallyReplaceable_t, swift::IsExactSelfClass_t, swift::IsDistributed_t, swift::IsRuntimeAccessible_t)","signatureAssert":"Assertion failed: (allowsInterestingScopes || scope == SubclassScope::NotApplicable && \"SubclassScope on specialization or non-signature-optimized thunk\"), function validateSubclassScope","signatureNext":"SILFunction::create"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
class a {
  open func b(c: Double) -> Double {
  }
  @derivative(of: b)
  open func d(c: Double) -> (value: Double, pullback: (Double) -> Double) {
  }
}
