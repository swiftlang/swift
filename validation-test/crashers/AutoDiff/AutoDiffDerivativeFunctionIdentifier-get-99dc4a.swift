// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck","-experimental-skip-non-exportable-decls","-emit-tbd-path","/dev/null"],"kind":"emit-module","signature":"swift::AutoDiffDerivativeFunctionIdentifier::get(swift::AutoDiffDerivativeFunctionKind, swift::IndexSubset*, swift::GenericSignature, swift::ASTContext&)","signatureAssert":"Assertion failed: (parameterIndices), function get","signatureNext":"SILSymbolVisitorImpl::addAutoDiffDerivativeFunction"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -enable-library-evolution -experimental-lazy-typecheck -experimental-skip-non-exportable-decls -emit-tbd-path /dev/null %s
@differentiable() func c() {
}
