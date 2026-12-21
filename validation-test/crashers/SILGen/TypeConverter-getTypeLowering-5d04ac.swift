// {"kind":"emit-silgen","signature":"swift::Lowering::TypeConverter::getTypeLowering(swift::Lowering::AbstractionPattern, swift::Type, swift::TypeExpansionContext)","signatureAssert":"Assertion failed: (hasNoNontrivialLexicalLeaf && \"Found non-trivial lexical leaf in non-trivial non-lexical type?!\"), function verifyLexicalLowering","signatureNext":"computeLoweredTupleType"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class b {
}
struct c<e, d> where e == String {
  enum f {
    case g(d, [d])
    indirect case i(f, e)
  }
}
func h(j: b) {
  let a: c.f = .i(.g(j, []), "")
}
