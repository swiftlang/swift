// {"extraArgs":["-enable-experimental-feature","StaticAssert"],"kind":"emit-sil","signature":"swift::ConstExprFunctionState::computeConstantValueBuiltin(swift::BuiltinInst*)","signatureAssert":"Assertion failed: (RHS.U.VAL != 0 && \"Divide by zero?\"), function udiv","signatureNext":"ConstExprFunctionState::computeConstantValue"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature StaticAssert %s
// REQUIRES: swift_feature_StaticAssert
struct e {
  var a, b: Int
  var c, d: Int
  func g() -> Int {
    d - c
  }
}
func f() {
  #assert(0 / e(a: 1, b: 1, c: 1, d: 1).g() == 0)
}
