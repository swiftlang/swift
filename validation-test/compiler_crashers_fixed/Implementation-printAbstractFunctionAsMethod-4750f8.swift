// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-emit-clang-header-path","/dev/null","-disable-objc-attr-requires-foundation-module"],"kind":"typecheck","original":"e3524ddb","signature":"swift::DeclAndTypePrinter::Implementation::printAbstractFunctionAsMethod(swift::AbstractFunctionDecl*, bool, bool, swift::SubscriptDecl const*)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"DeclAndTypePrinter::Implementation::visitSubscriptDecl"}
// RUN: not %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -emit-clang-header-path /dev/null -disable-objc-attr-requires-foundation-module %s
// REQUIRES: objc_interop
@objc class a {
  @objc subscript( Int)  Double {
  }
