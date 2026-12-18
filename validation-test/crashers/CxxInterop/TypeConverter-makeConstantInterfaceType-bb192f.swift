// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"d934172d","signature":"swift::Lowering::TypeConverter::makeConstantInterfaceType(swift::SILDeclRef)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"Lowering::TypeConverter::getConstantInfo"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-path /dev/null %s
protocol a
  public struct b {
    c : Int    dynamic var d: some a {
      get
    }
  }
  extension b {
    @_dynamicReplacement(for:d) public  e: some a {
      {
