// {"extraArgs":["-experimental-skip-non-exportable-decls","-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-module","original":"74f607ea","signature":"swift::serialization::Serializer::DeclSerializer::addInherited(swift::InheritedTypes, llvm::SmallVectorImpl<unsigned long long>&)","signatureAssert":"Assertion failed: ((allowCompilerErrors() || !typeToSerialize || !typeToSerialize->hasError()) && \"serializing type with an error\"), function addTypeRef","signatureNext":"Serializer::DeclSerializer::visitClassDecl"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-skip-non-exportable-decls -enable-library-evolution -experimental-lazy-typecheck %s
open class a {
  class b: c {
  }
}
