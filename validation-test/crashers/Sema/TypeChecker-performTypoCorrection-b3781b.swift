// {"kind":"typecheck","original":"3c5e93a3","signature":"swift::TypeChecker::performTypoCorrection(swift::DeclContext*, swift::DeclRefKind, swift::Type, swift::optionset::OptionSet<swift::NLFlags, unsigned int>, swift::TypoCorrectionResults&, swift::GenericSignature, unsigned int)","signatureAssert":"Assertion failed: (!baseTypeOrNull || !baseTypeOrNull->hasTypeParameter() || genericSig), function performTypoCorrection","signatureNext":"MissingMemberFailure::diagnoseAsError"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a<b> {
  func .<
  let c: b {
    c.d
  }
}
