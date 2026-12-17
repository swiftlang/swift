// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-module","signature":"void swift::serialization::Serializer::DeclSerializer::verifyAttrSerializable<swift::ClassDecl>(swift::ClassDecl const*)","signatureAssert":"Assertion failed: (Attr->canAppearOnDecl(D) && \"attribute cannot appear on a \" \"Class\"), function verifyAttrSerializable","signatureNext":"Serializer::DeclSerializer::visitClassDecl"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
@frozen public class p {
}
