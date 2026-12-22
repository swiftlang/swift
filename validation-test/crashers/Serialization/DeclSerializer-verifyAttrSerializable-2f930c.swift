// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-module","signature":"void swift::serialization::Serializer::DeclSerializer::verifyAttrSerializable<swift::DestructorDecl>(swift::DestructorDecl const*)","signatureAssert":"Assertion failed: (Attr->canAppearOnDecl(D) && \"attribute cannot appear on a \" \"Destructor\"), function verifyAttrSerializable","signatureNext":"Serializer::DeclSerializer::visitDestructorDecl"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public class a {
  private deinit {
  }
}
