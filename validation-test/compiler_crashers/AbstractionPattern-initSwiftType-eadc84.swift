// {"kind":"emit-silgen","signature":"swift::Lowering::AbstractionPattern::initSwiftType(swift::SubstitutionMap, swift::CanGenericSignature, swift::CanType, swift::Lowering::AbstractionPattern::Kind)","signatureAssert":"Assertion failed: (signature || !origType->hasTypeParameter()), function initSwiftType","signatureNext":"Lowering::TypeConverter::getLoweredFormalTypes"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func a<b, c>(d: () throws(c) -> b) {
  func e() throws(c) {
  }
}
