// {"extraArgs":["-O","-enable-sil-opaque-values"],"kind":"emit-sil","original":"70aab3eb","signature":"getCallDestructure(swift::FullApplySite)","signatureAssert":"Assertion failed: (pseudoResult->use_empty() && \"pseudo result can only be used by a single destructure_tuple\"), function getCallDestructure","signatureNext":"ApplyRewriter::convertApplyWithIndirectResults"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -enable-sil-opaque-values %s
protocol a {
  func b<c>(
    _: c
  ) -> (Int, c)
}
func d<e: a, c>(
  f: e,
  h: c
) {
  do {
    let g = f.b(h)
    fatalError()
  }
}
