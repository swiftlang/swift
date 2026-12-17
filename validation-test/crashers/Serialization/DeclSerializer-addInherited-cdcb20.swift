// {"extraArgs":["-experimental-skip-non-exportable-decls","-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-module","original":"280d9319","signature":"swift::serialization::Serializer::DeclSerializer::addInherited(swift::InheritedTypes, llvm::SmallVectorImpl<unsigned long long>&)","signatureAssert":"Assertion failed: ((allowCompilerErrors() || !typeToSerialize || !typeToSerialize->hasError()) && \"serializing type with an error\"), function addTypeRef","signatureNext":"Serializer::DeclSerializer::visitStructDecl"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-skip-non-exportable-decls -enable-library-evolution -experimental-lazy-typecheck %s
public
  struct a
{
  struct b: c {
  }
}
