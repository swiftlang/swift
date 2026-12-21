// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-module","original":"91da031a","signature":"void swift::serialization::Serializer::DeclSerializer::verifyAttrSerializable<swift::ParamDecl>(swift::ParamDecl const*)","signatureAssert":"Assertion failed: (Attr->canAppearOnDecl(D) && \"attribute cannot appear on a \" \"Param\"), function verifyAttrSerializable","signatureNext":"Serializer::DeclSerializer::visitParamDecl"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
struct a {
  var b: Float
}
func c(d: a, @noDerivative e: Float) -> Float {
  do {
    return d.b
  }
}
