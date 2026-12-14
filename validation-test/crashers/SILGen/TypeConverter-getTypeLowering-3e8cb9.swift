// {"kind":"emit-silgen","signature":"swift::Lowering::TypeConverter::getTypeLowering(swift::Lowering::AbstractionPattern, swift::Type, swift::TypeExpansionContext)","signatureAssert":"Assertion failed: (hasNoNontrivialLexicalLeaf && \"Found non-trivial lexical leaf in non-trivial non-lexical type?!\"), function verifyLexicalLowering","signatureNext":"emitIndirectResultParameters"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b> {
}
struct c {
}
protocol d {
  associatedtype e
  static func g() -> e
}
enum h: d {
  static func g() -> some Any {
    ""
  }
}
struct i<f> {
  let j: f
}
struct k<l> {
  var m: l
  var q: i<h.e>
}
func n() -> k<a<c>> {
}
