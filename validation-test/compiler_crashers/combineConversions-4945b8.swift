// {"kind":"emit-silgen","signature":"combineConversions(swift::Lowering::SILGenFunction&, swift::Lowering::Conversion const&, swift::Lowering::Conversion const&)","signatureAssert":"Assertion failed: (inner.getResultType() == outer.getSourceType() && \"unexpected intermediate conversion\"), function isCombinableConversion","signatureNext":"Lowering::ConvertingInitialization::tryPeephole"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
@preconcurrency func a<b>(c: b, d: ()?) -> @MainActor () -> b {
}
func e<b>(_: b) {
  e(a(c: 0, d: nil))
}
