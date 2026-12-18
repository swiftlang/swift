// {"kind":"typecheck","signature":"swift::ParamDecl::getDefaultValueStringRepresentation(llvm::SmallVectorImpl<char>&) const","signatureAssert":"Assertion failed: (DefaultValueAndFlags.getPointer() && \"default value not provided yet\"), function getDefaultValueStringRepresentation","signatureNext":"CallerSideDefaultArgExprRequest::evaluate"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
class a<b, c {
  init<d>(
    _: d e: b, i: c,
      () =
      #f
  class g<c>: a<b, c>
    func h(e: b) {
      g(c
      e
      : e, i : 0
