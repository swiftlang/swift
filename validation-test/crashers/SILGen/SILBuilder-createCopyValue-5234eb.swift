// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","original":"65594094","signature":"swift::SILBuilder::createCopyValue(swift::SILLocation, swift::SILValue)","signatureAssert":"Assertion failed: (!operand->getType().isTrivial(getFunction()) && \"Should not be passing trivial values to this api. Use instead \" \"emitCopyValueOperation\"), function createCopyValue","signatureNext":"Lowering::ManagedValue::formallyMaterialize"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
func a<b>(_: b) {
}
func c<b>(_: b) {
}
func d<each e>(g: repeat each e) {
  let f = (repeat c(each g))
  a(f)
}
