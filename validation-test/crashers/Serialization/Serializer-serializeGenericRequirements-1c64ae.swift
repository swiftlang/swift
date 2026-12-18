// {"extraArgs":["-experimental-skip-non-inlinable-function-bodies","-experimental-skip-non-exportable-decls","-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-module","original":"4a23c2e8","signature":"swift::serialization::Serializer::serializeGenericRequirements(llvm::ArrayRef<swift::Requirement>, llvm::SmallVectorImpl<unsigned long long>&)","signatureAssert":"Assertion failed: ((allowCompilerErrors() || !typeToSerialize || !typeToSerialize->hasError()) && \"serializing type with an error\"), function addTypeRef","signatureNext":"Serializer::writeRequirementSignature"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-skip-non-inlinable-function-bodies -experimental-skip-non-exportable-decls -enable-library-evolution -experimental-lazy-typecheck %s
protocol a {
  associatedtype b
}
protocol c: a {
  associatedtype a where b == d
}
struct e: c {
}
struct f {
  typealias g = e
}
public func h<i>(j: i.g) where i == f
