// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","original":"a8511ec0","signature":"SILGenExtension::emitExtension(swift::ExtensionDecl*)","signatureAssert":"Assertion failed: (Val && \"isa<> used on a null pointer\"), function doit","signatureNext":"Lowering::SILGenModule::visitExtensionDecl"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
extension a {
}
