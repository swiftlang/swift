// {"kind":"emit-irgen","signature":"swift::Lowering::TypeConverter::getTypeLowering(swift::SILType, swift::TypeExpansionContext, swift::CanGenericSignature)","signatureAssert":"Assertion failed: (OrigType == signature.getReducedType(origType)), function initSwiftType","signatureNext":"SignatureExpansion::expand"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
protocol a {
  associatedtype b
}
protocol c {
  var d: Bool {
    get
  }
}
@available(SwiftStdlib 6.0, *)
struct e<each f> {
  struct g<each h: a> where repeat each f == (each h).b {
  }
}
@available(SwiftStdlib 6.0, *)
extension e.g: c {
  var d: Bool {
    true
  }
}
