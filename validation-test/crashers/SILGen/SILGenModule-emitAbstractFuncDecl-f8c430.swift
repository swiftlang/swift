// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenModule::emitAbstractFuncDecl(swift::AbstractFunctionDecl*)","signatureAssert":"Assertion failed: (Kind && \"Derivative function kind has not yet been resolved\"), function getDerivativeKind","signatureNext":"Lowering::SILGenModule::emitFunction"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
@derivative(of: c) public func d() {
}
