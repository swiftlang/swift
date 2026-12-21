// {"kind":"typecheck","original":"05f65a05","signature":"swift::DeclContext::getSelfInterfaceType() const","signatureAssert":"Assertion failed: (isTypeContext()), function getSelfInterfaceType","signatureNext":"TypeChecker::checkReferencedGenericParams"}
// The C++ parser marks only the accessors of a top-level subscript invalid, not the subscript;
// ASTGen marks the subscript invalid, so its generic parameters are never checked.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
subscript(some a )  Double
