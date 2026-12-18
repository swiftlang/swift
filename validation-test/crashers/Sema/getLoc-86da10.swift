// {"kind":"typecheck","original":"17428765","signature":"swift::constraints::getLoc(swift::ASTNode)","signatureAssert":"Assertion failed: (detail::isPresent(Val) && \"dyn_cast on a non-existent value\"), function dyn_cast","signatureNext":"ExtraneousPropertyWrapperUnwrapFailure::diagnoseAsError"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
@propertyWrapper struct a {
  wrappedValue : Bool  var projectedValue  init(projectedValue  Bool
}
func b(@a  Bool)
b
