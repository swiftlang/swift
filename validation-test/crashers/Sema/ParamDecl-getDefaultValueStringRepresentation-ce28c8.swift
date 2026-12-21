// {"kind":"typecheck","signature":"swift::ParamDecl::getDefaultValueStringRepresentation(llvm::SmallVectorImpl<char>&) const","signatureAssert":"Assertion failed: (DefaultValueAndFlags.getPointer() && \"default value not provided yet\"), function getDefaultValueStringRepresentation","signatureNext":"CallerSideDefaultArgExprRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a<b, c {
  init<d>(
    _: d e: b, i: c,
      () =
      #f
  class g<c>: a<b, c>
    func h(e: b) {
      g(c,
      e
      : e, i : 0
