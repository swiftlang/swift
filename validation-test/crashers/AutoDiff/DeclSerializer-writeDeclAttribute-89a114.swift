// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"e53a752e","signature":"swift::serialization::Serializer::DeclSerializer::writeDeclAttribute(swift::Decl const*, swift::DeclAttribute const*)","signatureAssert":"Assertion failed: (indices && \"Parameter indices must be resolved\"), function writeDiffParamIndices","signatureNext":"Serializer::DeclSerializer::visit"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
a {
  struct b {
    @differentiable() var c: <#type#>
  }
}
