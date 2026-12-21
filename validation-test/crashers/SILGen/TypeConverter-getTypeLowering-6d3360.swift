// {"kind":"emit-silgen","signature":"swift::Lowering::TypeConverter::getTypeLowering(swift::Lowering::AbstractionPattern, swift::Type, swift::TypeExpansionContext)","signatureAssert":"Assertion failed: (hasNoNontrivialLexicalLeaf && \"Found non-trivial lexical leaf in non-trivial non-lexical type?!\"), function verifyLexicalLowering","signatureNext":"SILFunction::getLoweredRValueType"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol b {
  associatedtype c
  static func d() -> c
}
enum e: b {
  static func d() -> some Any {
    ""
  }
}
struct f<i> {
  let g: i
}
struct h<a> {
  var j: f<e.c>
}
