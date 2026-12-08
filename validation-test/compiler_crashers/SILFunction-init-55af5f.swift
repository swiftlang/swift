// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::SILFunction::init(swift::SILLinkage, llvm::StringRef, swift::CanTypeWrapper<swift::SILFunctionType>, swift::ActorIsolation, swift::GenericEnvironment*, swift::IsBare_t, swift::IsTransparent_t, swift::SerializedKind_t, swift::ProfileCounter, swift::IsThunk_t, swift::SubclassScope, swift::Inline_t, swift::EffectsKind, swift::SILDebugScope const*, swift::IsDynamicallyReplaceable_t, swift::IsExactSelfClass_t, swift::IsDistributed_t, swift::IsRuntimeAccessible_t)","signatureAssert":"Assertion failed: (!LoweredType->hasTypeParameter() && \"function type has open type parameters\"), function init","signatureNext":"SILFunction::SILFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
enum a<b>: Error {
}
struct c<d> {
}
public class e<d> {
}
public protocol f {
  associatedtype g
  func h<i>(
    j: i,
    l: e<g>
  ) throws -> e<g>
}
struct k: f {
  typealias g = c<c<Int>>
  func h<i>(
    j: i,
    l: e<g>
  ) throws(a<i>) -> e<g> {
    l
  }
}
