// {"extraArgs":["-gdwarf-types"],"kind":"emit-irgen","original":"d4752f64","signature":"swift::Lowering::AbstractionPattern::initSwiftType(swift::SubstitutionMap, swift::CanGenericSignature, swift::CanType, swift::Lowering::AbstractionPattern::Kind)","signatureAssert":"Assertion failed: (signature || !origType->hasTypeParameter()), function initSwiftType","signatureNext":"IRGenModule::getTypeInfoForUnlowered"}
// RUN: not --crash %target-swift-frontend -emit-irgen -gdwarf-types %s
enum a<b: ExpressibleByIntegerLiteral & Equatable>: b {
  case c
}
