// {"extraArgs":["-enable-sil-opaque-values","-enable-library-evolution"],"kind":"emit-sil","original":"409d1610","signature":"swift::SILBuilder::createCopyValue(swift::SILLocation, swift::SILValue)","signatureAssert":"Assertion failed: (!operand->getType().isTrivial(getFunction()) && \"Should not be passing trivial values to this api. Use instead \" \"emitCopyValueOperation\"), function createCopyValue","signatureNext":"SILCloner::visitCopyValueInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -enable-library-evolution %s
// REQUIRES: OS=macosx
import _Differentiation
public enum a {
}
protocol b: Differentiable {
}
public struct c: b {
  public static func l(_: c, _: c) -> d<c> {
  }
}
public struct d<e> {
  public var f: Double
}
@inlinable
func g(
  h: c,
  i: a
) {
  valueWithPullback(at: h) { k in
    let j = i
    return c.l(k, k).f
  }
}
