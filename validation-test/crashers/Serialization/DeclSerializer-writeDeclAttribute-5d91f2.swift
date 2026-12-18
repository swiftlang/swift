// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"1c2a69aa","signature":"swift::serialization::Serializer::DeclSerializer::writeDeclAttribute(swift::Decl const*, swift::DeclAttribute const*)","signatureAssert":"Assertion failed: (afd && \"Missing replaced decl!\"), function writeDeclAttribute","signatureNext":"Serializer::DeclSerializer::visit"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
a {
  struct b {
    @_dynamicReplacement(for:) var c: <#type#>
  }
}
