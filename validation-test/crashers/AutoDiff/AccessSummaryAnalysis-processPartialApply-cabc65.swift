// {"kind":"emit-sil","original":"23bb9663","signature":"swift::AccessSummaryAnalysis::processPartialApply(swift::AccessSummaryAnalysis::FunctionInfo*, unsigned int, swift::PartialApplyInst*, swift::Operand*, swift::BottomUpIPAnalysis::BottomUpFunctionOrder<swift::AccessSummaryAnalysis::FunctionInfo>&)","signatureAssert":"Assertion failed: (llvm::all_of(apply->getUses(), hasExpectedUsesOfNoEscapePartialApply) && \"noescape partial_apply has unexpected use!\"), function processPartialApply","signatureNext":"AccessSummaryAnalysis::processArgument"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
func a<b, c>(
  _: b, _: c, _: Double, _: Bool
) -> c {
}
class d {
  var e = 1.0
}
func f<b>(_: inout b, m: (b) -> Void) {
}
struct g {
  var n: Int
  mutating func h(i: d, o: Bool) {
    f(&i.e) { l in
      gradient(at: Float(), l) { j, k in
        n
        return a(j, j, k, o)
      }
    }
  }
}
