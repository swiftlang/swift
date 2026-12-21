// {"kind":"typecheck","original":"ad4e7171","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (isTypeContext()), function getSelfInterfaceType"}
// The C++ parser diagnoses a subscript outside a type but leaves it valid (unlike 'init');
// ASTGen marks it invalid, so Sema skips the generic-parameter check that asserts.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
extension {
a {
subscript<b>->b
