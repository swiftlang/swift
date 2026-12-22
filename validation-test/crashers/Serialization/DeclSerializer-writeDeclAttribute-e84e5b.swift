// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"ea518c78","signature":"swift::serialization::Serializer::DeclSerializer::writeDeclAttribute(swift::Decl const*, swift::DeclAttribute const*)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"Serializer::DeclSerializer::visit"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
a {
  @_typeEraser(b) struct c {
  }
}
