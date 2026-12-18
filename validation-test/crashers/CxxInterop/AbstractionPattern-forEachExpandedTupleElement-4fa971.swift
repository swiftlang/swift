// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"7bcc6da3","signature":"swift::Lowering::AbstractionPattern::forEachExpandedTupleElement(swift::CanType, llvm::function_ref<void (swift::Lowering::AbstractionPattern, swift::CanType, swift::TupleTypeElt const&)>) const","signatureAssert":"Assertion failed: (matchesTuple(substType)), function forEachExpandedTupleElement","signatureNext":"LowerType::visitTupleType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-path /dev/null %s
enum a<b, c, each d> {
  case ((repeat each d))
}
struct e<each d> {
  var g: a<Int, String>
}
public
  struct f
{
  var h: e<>
}
