// {"extraArgs":["-enable-library-evolution","-emit-api-descriptor-path","/dev/null","-experimental-lazy-typecheck"],"kind":"typecheck","original":"1c3225c5","signature":"swift::autodiff::getFunctionSemanticResults(swift::AnyFunctionType const*, swift::IndexSubset const*, llvm::SmallVectorImpl<swift::AutoDiffSemanticFunctionResultType>&)::$_0::operator()(swift::AnyFunctionType const*, unsigned int) const","signatureNext":"getFunctionSemanticResultIndices"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-library-evolution -emit-api-descriptor-path /dev/null -experimental-lazy-typecheck %s
public
  class a
{
  public
    struct b
  {
    @differentiable mutating func c()
  }
}
