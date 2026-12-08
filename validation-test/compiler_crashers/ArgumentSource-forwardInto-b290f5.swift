// {"kind":"emit-silgen","signature":"swift::Lowering::ArgumentSource::forwardInto(swift::Lowering::SILGenFunction&, swift::Lowering::AbstractionPattern, swift::Lowering::Initialization*, swift::Lowering::TypeLowering const&) &&","signatureAssert":"Assertion failed: (destTL.getLoweredType() == SGF.getLoweredType(origFormalType, substFormalType)), function forwardInto","signatureNext":"ArgEmitter::emitPackArg"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a<b> {
  associatedtype b
}
func c() -> a<Int> {
}
func d<each e>(
  _: inout Int,
  _: repeat () -> a<each e>
) {
  var f = 0
  d(&f, c)
}
