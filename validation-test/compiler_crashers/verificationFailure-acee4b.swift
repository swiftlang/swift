// {"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitMoveValueInst"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
enum b {
  case d(Float)
  case e(Float)
  case q(Float)
}
func f(i: b) -> Float {
  switch i {
  case .d(let g):
    return g
  case .e(let a):
    return a
  case .q(let c):
    return c
  }
}
struct h {
  var r: Float
  func k(j: Float, p: Float) -> Float {
    r
  }
}
func l(n: h, j: Float) -> Float {
  let m: @differentiable(    Float, @noDerivative Float)  -> Float = n.k
  return gradient(at: j) { o in
    4.0
  }
}
