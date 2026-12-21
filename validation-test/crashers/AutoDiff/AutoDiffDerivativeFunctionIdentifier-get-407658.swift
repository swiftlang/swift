// {"extraArgs":["-experimental-skip-all-function-bodies","-emit-api-descriptor-path","/dev/null","-experimental-lazy-typecheck"],"kind":"typecheck","original":"69223be1","signature":"swift::AutoDiffDerivativeFunctionIdentifier::get(swift::AutoDiffDerivativeFunctionKind, swift::IndexSubset*, swift::GenericSignature, swift::ASTContext&)","signatureAssert":"Assertion failed: (parameterIndices), function get","signatureNext":"SILWitnessVisitor::addAutoDiffDerivativeMethodsIfRequired"}
// RUN: not --crash %target-swift-frontend -typecheck -experimental-skip-all-function-bodies -emit-api-descriptor-path /dev/null -experimental-lazy-typecheck %s
public
  protocol a
{
  @differentiable
  func b
}
