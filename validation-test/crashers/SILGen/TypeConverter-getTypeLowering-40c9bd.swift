// {"kind":"emit-silgen","signature":"swift::Lowering::TypeConverter::getTypeLowering(swift::SILType, swift::TypeExpansionContext, swift::CanGenericSignature)","signatureAssert":"Assertion failed: (OrigType == signature.getReducedType(origType)), function initSwiftType","signatureNext":"getSILBoxFieldLoweredType"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class b {
}
struct c<e, d> where e == Comparable {
  enum f {
    case g(d, [d])
    indirect case i(f, e)
  }
}
func h(j: b) {
  let a: c.f = .i(.g(j, []), "")
}
