// {"kind":"emit-silgen","signature":"swift::Lowering::ArgumentSource::forwardInto(swift::Lowering::SILGenFunction&, swift::Lowering::AbstractionPattern, swift::Lowering::Initialization*, swift::Lowering::TypeLowering const&) &&","signatureAssert":"Assertion failed: (destTL.getLoweredType() == SGF.getLoweredType(origFormalType, substFormalType)), function forwardInto","signatureNext":"emitEnumElementPayloads"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a<b> {
  associatedtype b
  func c() -> b
}
protocol d: a {
}
class e<f> {
  func c() {
  }
}
class i<f, g>: e<g>, d {
  init(h: g, fn: f) {
  }
}
indirect enum j<k> {
  case l((k) -> a<k>, k)
}
func m() {
  let n = ()
  let q: j = .l(
    { o in
      i(h: o) {
      }
    }, n)
}
