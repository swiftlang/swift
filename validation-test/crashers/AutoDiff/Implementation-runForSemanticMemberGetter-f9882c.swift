// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"3aa7cf2d","signature":"swift::autodiff::PullbackCloner::Implementation::runForSemanticMemberGetter()","signatureAssert":"Assertion failed: (pullback.getIndirectResults().size() == 1), function runForSemanticMemberGetter","signatureNext":"PullbackCloner::Implementation::run"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
// REQUIRES: OS=macosx
import _Differentiation
@available(SwiftStdlib 5.9, *)
public struct a<b: Differentiable, each c>: Differentiable {
  public var d: b
}
