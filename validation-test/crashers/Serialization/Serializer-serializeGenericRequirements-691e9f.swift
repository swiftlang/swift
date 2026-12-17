// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-module","original":"a8511ec0","signature":"swift::serialization::Serializer::serializeGenericRequirements(llvm::ArrayRef<swift::Requirement>, llvm::SmallVectorImpl<unsigned long long>&)","signatureAssert":"Assertion failed: ((allowCompilerErrors() || !typeToSerialize || !typeToSerialize->hasError()) && \"serializing type with an error\"), function addTypeRef","signatureNext":"Serializer::writeASTBlockEntity"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
class a<b> {
}
protocol c {
  associatedtype d
}
extension c where Self: a<d> {
}
