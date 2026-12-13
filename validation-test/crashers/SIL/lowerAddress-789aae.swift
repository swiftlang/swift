// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"swift::lowerAddress(swift::SILPassManager*, swift::SILFunction*)","signatureAssert":"Assertion failed: (hasOnlyIncidentalUses(inst, preserveDebugInfo)), function forceDelete","signatureNext":"SILPassManager::runPassOnFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
func c<each d>(_: repeat each d) -> (Int, repeat each d) {
}
func e<g, f>(a: g, b: f) -> (Int, g, f) {
  c(a, b)
}
