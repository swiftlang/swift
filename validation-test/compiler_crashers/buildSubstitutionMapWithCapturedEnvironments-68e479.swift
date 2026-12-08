// {"kind":"emit-silgen","signature":"swift::buildSubstitutionMapWithCapturedEnvironments(swift::SubstitutionMap, swift::GenericSignature, llvm::ArrayRef<swift::GenericEnvironment*>)","signatureAssert":"Assertion failed: ((!baseSubMap && !genericSigWithCaptures) || baseSubMap.getGenericSignature()->isEqual(genericSigWithCaptures)), function buildSubstitutionMapWithCapturedEnvironments","signatureNext":"Lowering::TypeConverter::getSubstitutionMapWithCapturedEnvironments"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b, c> {
  func d<e>(f: e) {
    var g: e {
    }
    func h<i>() -> a<e, i> {
      let j = g
    }
  }
}
