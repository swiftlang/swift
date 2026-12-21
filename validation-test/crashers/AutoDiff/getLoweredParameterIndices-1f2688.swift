// {"extraArgs":["-experimental-skip-all-function-bodies","-emit-api-descriptor-path","/dev/null","-experimental-lazy-typecheck"],"kind":"typecheck","original":"69223be1","signature":"swift::autodiff::getLoweredParameterIndices(swift::IndexSubset*, swift::AnyFunctionType*)","signatureNext":"SILSymbolVisitorImpl::addAutoDiffLinearMapFunction"}
// RUN: not --crash %target-swift-frontend -typecheck -experimental-skip-all-function-bodies -emit-api-descriptor-path /dev/null -experimental-lazy-typecheck %s
public
  protocol a
{}
extension a {
  @inlinable@differentiable
  func b
}
