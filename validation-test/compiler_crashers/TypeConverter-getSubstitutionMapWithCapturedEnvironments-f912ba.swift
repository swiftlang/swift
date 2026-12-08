// {"kind":"emit-silgen","signature":"swift::Lowering::TypeConverter::getSubstitutionMapWithCapturedEnvironments(swift::SILDeclRef, swift::CaptureInfo const&, swift::SubstitutionMap)","signatureAssert":"Assertion failed: (Ptr && \"Cannot dereference a null GenericSignature!\"), function operator->","signatureNext":"emitSpecializedAccessorFunctionRef"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b> {
}
struct c {
}
extension a where b == c {
  func g(d: b) {
    lazy var h = d
    func e() {
      var f = h
    }
  }
}
