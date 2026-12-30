// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"(anonymous namespace)::ApplyRewriter::convertApplyWithIndirectResults()","signatureAssert":"Assertion failed: (std::distance(directResults.begin(), directResults.end()) == 1), function visitCallResults","signatureNext":"lowerAddress"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
func a<b>(_: b) -> (b, Never) {
}
func c() {
  a(1)
}
