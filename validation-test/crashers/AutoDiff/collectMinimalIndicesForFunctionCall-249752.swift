// {"kind":"emit-sil","original":"b2fe35e9","signature":"swift::autodiff::collectMinimalIndicesForFunctionCall(swift::FullApplySite, swift::AutoDiffConfig const&, swift::DifferentiableActivityInfo const&, llvm::SmallVectorImpl<swift::SILValue>&, llvm::SmallVectorImpl<unsigned int>&, llvm::SmallVectorImpl<unsigned int>&)","signatureAssert":"Assertion failed: (llvm::any_of(results, [&](SILValue result) { return activityInfo.isActive(result, parentConfig); })), function collectMinimalIndicesForFunctionCall","signatureNext":"LinearMapInfo::getLinearMapType"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null %s
// REQUIRES: OS=macosx
import _Differentiation
protocol a: Differentiable {
  @differentiable()
  mutating func b(c: Self, d: Float)
}
struct e {
  struct f: a {
    var g: Float
    var h: Float
    mutating func b(c: f, d: Float) {
      if g > h {
        withUnsafeMutablePointer(to: &g) {
          $0
        }
      }
    }
  }
}
