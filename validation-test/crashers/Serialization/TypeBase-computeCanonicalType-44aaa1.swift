// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"bf67dfa3","signature":"swift::TypeBase::computeCanonicalType()","signatureAssert":"Assertion failed: (Result->isCanonical()), function computeCanonicalType","signatureNext":"Serializer::DeclSerializer::visitFuncDecl"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
protocol a where b == Self
}
c {
  protocol d {
      func e<each f: a>(_: repeat each f)
