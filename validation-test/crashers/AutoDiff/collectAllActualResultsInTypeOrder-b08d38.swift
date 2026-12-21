// {"kind":"emit-sil","signature":"swift::autodiff::collectAllActualResultsInTypeOrder(swift::FullApplySite, llvm::ArrayRef<swift::SILValue>, llvm::SmallVectorImpl<swift::SILValue>&)","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"PullbackCloner::Implementation::buildPullbackCall"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
struct a: Differentiable {
  @differentiable()
  subscript(b: Double) -> Double {
    get {
    }
    _modify {
    }
  }
}
