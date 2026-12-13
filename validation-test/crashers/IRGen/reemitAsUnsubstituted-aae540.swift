// {"kind":"emit-irgen","signature":"swift::irgen::reemitAsUnsubstituted(swift::irgen::IRGenFunction&, swift::SILType, swift::SILType, swift::irgen::Explosion&, swift::irgen::Explosion&)","signatureAssert":"Assertion failed: (NextValue < Values.size()), function claimNext","signatureNext":"emitApplyArgument"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
func f(z: () -> Double) -> Double {
  z()
}
struct n: ~Copyable {
  func p() -> Int {
    1
  }
  deinit {
  }
}
func q<r>(ae: [r]) -> Int {
  let s = n()
  f {
    Double(s.p() + ae.count)
  }
  return Int()
}
