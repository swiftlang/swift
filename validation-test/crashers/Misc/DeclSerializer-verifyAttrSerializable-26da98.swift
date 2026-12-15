// {"frontendArgs":["-emit-sil","-experimental-lazy-typecheck","-enable-library-evolution","-emit-module-path","/dev/null"],"kind":"custom","signature":"void swift::serialization::Serializer::DeclSerializer::verifyAttrSerializable<swift::EnumDecl>(swift::EnumDecl const*)","signatureAssert":"Assertion failed: (Attr->canAppearOnDecl(D) && \"attribute cannot appear on a \" \"Enum\"), function verifyAttrSerializable","signatureNext":"Serializer::DeclSerializer::visitEnumDecl"}
// RUN: not --crash %target-swift-frontend -emit-sil -experimental-lazy-typecheck -enable-library-evolution -emit-module-path /dev/null %s
public final enum Z {
}
