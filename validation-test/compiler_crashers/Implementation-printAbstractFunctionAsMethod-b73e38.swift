// {"frontendArgs":["-typecheck","-enable-library-evolution","-experimental-lazy-typecheck","-emit-objc-header-path","/dev/null"],"kind":"custom","signature":"swift::DeclAndTypePrinter::Implementation::printAbstractFunctionAsMethod(swift::AbstractFunctionDecl*, bool, bool, swift::SubscriptDecl const*)","signatureAssert":"Assertion failed: (paramIndex == 0), function printAbstractFunctionAsMethod","signatureNext":"DeclAndTypePrinter::Implementation::printMembers"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-library-evolution -experimental-lazy-typecheck -emit-objc-header-path /dev/null %s
// REQUIRES: objc_interop
@objc class C {
  @objc(::) func f() {
  }
}
