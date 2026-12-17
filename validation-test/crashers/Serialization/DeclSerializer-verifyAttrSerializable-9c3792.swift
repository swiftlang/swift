// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-module","signature":"void swift::serialization::Serializer::DeclSerializer::verifyAttrSerializable<swift::AssociatedTypeDecl>(swift::AssociatedTypeDecl const*)","signatureAssert":"Assertion failed: (Attr->canAppearOnDecl(D) && \"attribute cannot appear on a \" \"AssociatedType\"), function verifyAttrSerializable","signatureNext":"Serializer::DeclSerializer::visitAssociatedTypeDecl"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public protocol a {
  public associatedtype b
}
