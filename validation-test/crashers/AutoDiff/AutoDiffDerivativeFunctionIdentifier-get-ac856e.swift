// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::AutoDiffDerivativeFunctionIdentifier::get(swift::AutoDiffDerivativeFunctionKind, swift::IndexSubset*, swift::GenericSignature, swift::ASTContext&)","signatureAssert":"Assertion failed: (parameterIndices), function get","signatureNext":"SILVTableVisitor::maybeAddAutoDiffDerivativeMethods"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public class a {
  @differentiable() func b()
}
