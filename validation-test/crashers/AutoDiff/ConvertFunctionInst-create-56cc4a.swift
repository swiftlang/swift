// {"extraArgs":["-O"],"kind":"emit-sil","original":"2c9bfe0e","signature":"swift::ConvertFunctionInst::create(swift::SILDebugLocation, swift::SILValue, swift::SILType, swift::SILModule&, swift::SILFunction*, swift::ConvertFunctionInst::Kind, swift::ValueOwnershipKind)","signatureAssert":"Assertion failed: ((!F || opTI->isABICompatibleWith(resTI, *F).isCompatible()) && \"Can not convert in between ABI incompatible function types\"), function create","signatureNext":"BridgedBuilder::createConvertFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
class a {
  var b: String
  init(_ b: String) {
    self.b = b
  }
}
enum c<p> {
  case s(a)
  case d(Int, p)
}
struct e<p>: Differentiable {
  var f: Float
  var g: p
  var t: c<p>
}
func h<p>(
  i: e<p>
) -> e<p> {
  var q = i
  return q
}
func r<p>(
  _ j: e<p>,
  _ k: c<p>,
  _ u: @escaping @differentiable(    e<p>, @noDerivative c<p>)  -> e<p>
) -> (e<p>, e<p>.TangentVector) {
  let (l, v) = valueWithPullback(at: j) { m in
    u(m, k)
  }
  let n = v(.zero)
  return (l, n)
}
public func o(w: Collection) {
  var x = e<Float>(
    f: 1.0,
    g: 2.0,
    t: .s(a(""))
  )
  for y in w {
    if let u = y as? @differentiable(      e<Float>, @noDerivative c<Float>)  -> e<Float> {
      r(x, .d(2, 3.14), u)
    }
  }
}
