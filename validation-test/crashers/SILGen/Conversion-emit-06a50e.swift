// {"kind":"emit-silgen","original":"149c5e5d","signature":"swift::Lowering::Conversion::emit(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ManagedValue, swift::Lowering::SGFContext) const","signatureAssert":"Assertion failed: (value.getType().getObjectType() == getReabstractionInputLoweredType().getObjectType()), function emit","signatureNext":"Lowering::ConvertingInitialization::copyOrInitValueInto"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
struct a {
  var b: String
}
func c(f: inout a, d: borrowing String) {
  let e = \a.b
  f[keyPath: e] = d
}
