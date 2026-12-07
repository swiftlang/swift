// {"kind":"emit-sil","signature":"(anonymous namespace)::SelectEnforcement::analyzeProjection(swift::SingleValueInstruction*)","signatureAssert":"Assertion failed: (!isa<BeginAccessInst>(user)), function checkUsesOfAccess","signatureNext":"SelectEnforcement::analyzeUsesOfBox"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
enum a: ~Copyable {
  case b(Any)
}
func c() {
  let d: a
  switch d {
  case let e:
    0
  }
}
