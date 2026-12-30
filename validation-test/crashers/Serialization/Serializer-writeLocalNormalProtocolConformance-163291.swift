// {"extraArgs":["-experimental-skip-non-exportable-decls","-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-module","original":"1b4350da","signature":"swift::serialization::Serializer::writeLocalNormalProtocolConformance(swift::NormalProtocolConformance*)","signatureAssert":"Assertion failed: ((allowCompilerErrors() || !typeToSerialize || !typeToSerialize->hasError()) && \"serializing type with an error\"), function addTypeRef","signatureNext":"Serializer::writeASTBlockEntitiesIfNeeded"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-skip-non-exportable-decls -enable-library-evolution -experimental-lazy-typecheck %s
public
  protocol a
{
  associatedtype b
}
public
  struct c
{
  struct d: a {
  }
}
