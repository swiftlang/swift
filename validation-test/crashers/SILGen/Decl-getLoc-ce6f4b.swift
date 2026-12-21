// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-silgen","original":"f87b1d0a","signature":"swift::Decl::getLoc(bool) const","signatureAssert":"Assertion failed: (Val && \"isa<> used on a null pointer\"), function doit","signatureNext":"finishStorageImplInfo"}
// The C++ parser replaces the pattern of 'let (b, c) { }' with a fake storage var, leaving 'b'
// and 'c' as members with no PatternBindingDecl; ASTGen keeps them in the binding.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -experimental-allow-module-with-compiler-errors %s
protocol a {
  let (b
c) {
  }
}
