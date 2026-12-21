// {"kind":"typecheck","original":"59a88c50","signature":"swift::constraints::SubscriptMisuseFailure::diagnoseAsError()","signatureAssert":"Assertion failed: (Start.isValid() == End.isValid() && \"Start and end should either both be valid or both be invalid!\"), function SourceRange","signatureNext":"UseSubscriptOperator::diagnose"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a {
  var `subscript` = `subscript`
  subscript() -> a
}
