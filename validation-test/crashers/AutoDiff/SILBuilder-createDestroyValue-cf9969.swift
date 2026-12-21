// {"extraArgs":["-enable-sil-opaque-values","-enable-library-evolution"],"kind":"emit-sil","original":"0bfd8037","signature":"swift::SILBuilder::createDestroyValue(swift::SILLocation, swift::SILValue, swift::IsDeadEnd_t)","signatureAssert":"Assertion failed: (!operand->getType().isTrivial(getFunction()) && \"Should not be passing trivial values to this api. Use instead \" \"emitDestroyValueOperation\"), function createDestroyValue","signatureNext":"SILCloner::visitDestroyValueInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values -enable-library-evolution %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
public enum a {
  case b
}
public enum c {
  case d
}
public struct e: Differentiable {
}
public func f(
  _: e,
  g: a,
  k: c
) -> Float {
}
@export(implementation)
func h(i: e) {
  valueWithPullback(at: i) { j in
    f(j, g: .b, k: .d)
  }
}
