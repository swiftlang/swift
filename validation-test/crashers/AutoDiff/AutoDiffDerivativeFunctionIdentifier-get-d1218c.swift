// {"extraArgs":["-experimental-skip-all-function-bodies","-emit-api-descriptor-path","/dev/null","-experimental-lazy-typecheck"],"kind":"typecheck","original":"69223be1","signature":"swift::AutoDiffDerivativeFunctionIdentifier::get(swift::AutoDiffDerivativeFunctionKind, swift::IndexSubset*, swift::GenericSignature, swift::ASTContext&)","signatureAssert":"Assertion failed: (parameterIndices), function get","signatureNext":"SILWitnessVisitor::addAutoDiffDerivativeMethodsIfRequired"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -experimental-skip-all-function-bodies -emit-api-descriptor-path /dev/null -experimental-lazy-typecheck %s
public
  protocol a
{
  @differentiable
  b
}
