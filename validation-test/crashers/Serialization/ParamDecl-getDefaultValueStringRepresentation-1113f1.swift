// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"16928868","signature":"swift::ParamDecl::getDefaultValueStringRepresentation(llvm::SmallVectorImpl<char>&) const","signatureAssert":"Assertion failed: (DefaultValueAndFlags.getPointer() && \"default value not provided yet\"), function getDefaultValueStringRepresentation","signatureNext":"Serializer::DeclSerializer::visitParamDecl"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
class a {
  init(
    a  =
      #b
  class c: a
