// {"extraArgs":["-enable-library-evolution"],"kind":"emit-sil","original":"4ca3f10c","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"verifyFlowSensitiveRules"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-library-evolution %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
enum a {
  case b
  case c
  case d
}
func e(f: a, g: Float) -> Float {
  switch f {
  case .b:
    return g
  case .c:
    return g
  case .d:
    var acc = g
    return acc
  }
}
public struct h {
  func q(g: Float) -> Float {
    g
  }
}
func i(j: h, g: Float) -> Float {
  let fn: @differentiable(reverse) (Float) -> Float = j.q
  return gradient(at: g, of: fn)
}
