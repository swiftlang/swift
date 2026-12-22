// {"kind":"emit-sil","signature":"swift::StackNesting::fixNesting(swift::SILFunction*)","signatureNext":"runOnFunctionRecursively"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
var p: Any {
  @_transparent _read {
  }
}
func i(_: Any) {
}
func j() {
  i(p)
}
