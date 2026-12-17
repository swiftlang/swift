// {"kind":"emit-sil","signature":"swift::SILInstruction::getStackDeallocation() const","signatureAssert":"Assertion failed: (Val && \"isa<> used on a null pointer\"), function doit","signatureNext":"StackNesting::fixNesting"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
var p: Any {
  _read {
  }
}
func i(_: Any) {
}
@_noLocks func j() {
  i(p)
}
