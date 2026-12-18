// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitManagedBufferWithCleanup(swift::SILValue, swift::Lowering::TypeLowering const&)","signatureAssert":"Assertion failed: (lowering.getLoweredType().getAddressType() == v->getType() || !silConv.useLoweredAddresses()), function emitManagedBufferWithCleanup","signatureNext":"createInputFunctionArgument"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
}
extension Int: a {
}
protocol c {
  associatedtype d
  func e() -> d
}
struct k: c {
  func e() -> some a {
    2
  }
}
struct f<b> where b == k.d {
  struct g {
    var h: b
  }
}
func i(
  j: consuming f<k.d>.g
) {
}
