// {"kind":"emit-silgen","signature":"swift::Lowering::TypeConverter::getTypeLowering(swift::Lowering::AbstractionPattern, swift::Type, swift::TypeExpansionContext)","signatureAssert":"Assertion failed: (hasNoNontrivialLexicalLeaf && \"Found non-trivial lexical leaf in non-trivial non-lexical type?!\"), function verifyLexicalLowering","signatureNext":"getSILFunctionType"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
}
struct c: a {
  var b: Int
  var d: String
}
struct e {
  var q: some a = c(b: 5, d: "")
}
func f() {
  let r = e()
  let g = {
    r
  }
}
