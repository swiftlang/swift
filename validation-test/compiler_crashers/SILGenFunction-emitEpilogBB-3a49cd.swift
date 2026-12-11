// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitEpilogBB(swift::SILLocation)","signatureAssert":"Assertion failed: (directResults.size() == F.getConventions().getNumExpandedDirectSILResults( getTypeExpansionContext())), function emitEpilogBB","signatureNext":"Lowering::SILGenFunction::emitEpilog"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-sil-opaque-values %s
struct a<b, c> {
  init(d: (b) -> c) {
  }
}
struct e {
  func f() -> some Any {
    let g = a<e, e> {
      $0
    }
    let h = g
    return (h, 0)
  }
}
