// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitEpilogBB(swift::SILLocation)","signatureAssert":"Assertion failed: (predBranch->getArgs().size() == epilogBB->args_size() && \"epilog predecessor arguments does not match block params\"), function prepareForEpilogBlockEmission","signatureNext":"Lowering::SILGenFunction::emitEpilog"}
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
    return (h, type(of: h))
  }
}
