// {"kind":"emit-irgen","signature":"swift::irgen::LinkEntity::getAlignment(swift::irgen::IRGenModule&) const","signatureNext":"IRGenModule::getAddrOfLLVMVariable"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
func a<b: Differentiable>(c: b) -> (
  Void, (b.TangentVector) -> b.TangentVector
) {
  (
    (),
    { d in
      let e = d
      return e
    }
  )
}
class f<b: Differentiable>: i<b> {
  @differentiable()
  override func eval(g h: b, g: Int) -> b {
    var i = h
    return i
  }
}
class i<b: Differentiable> {
  @differentiable()
  func eval(g h: b, g: Int) -> b {
    h
  }
}
