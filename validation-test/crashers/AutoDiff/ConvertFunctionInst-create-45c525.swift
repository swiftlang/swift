// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::ConvertFunctionInst::create(swift::SILDebugLocation, swift::SILValue, swift::SILType, swift::SILModule&, swift::SILFunction*, swift::ConvertFunctionInst::Kind, swift::ValueOwnershipKind)","signatureAssert":"Assertion failed: ((!F || opTI->isABICompatibleWith(resTI, *F).isCompatible()) && \"Can not convert in between ABI incompatible function types\"), function create","signatureNext":"SILCombiner::visitConvertFunctionInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
protocol a {
}
public class b: a, Differentiable {
}
class c: b {
}
struct j {
  func d() -> j? {
    self
  }
  func e() -> [Int] {
    Array()
  }
}
func f(p: j) -> (a, [Int]) {
  let g = c()
  let t = g
  let h = p
  let i =
    h.d().map { q in
      p.e()
    } ?? []
  return (t, i)
}
public func k<l: b>(g: l, r: Float) -> (Float, Float) {
  let m = gradient(at: g, r) { n, s in
    s
  }
  let o = gradient(at: r) { s in
    s
  }
  return (m.1, o)
}
