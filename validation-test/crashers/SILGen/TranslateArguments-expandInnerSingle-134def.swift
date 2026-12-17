// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","original":"a22f6a95","signature":"(anonymous namespace)::TranslateArguments::expandInnerSingle(swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType, (anonymous namespace)::ParamInfo)","signatureAssert":"Assertion failed: (!isFinished()), function claimNext","signatureNext":"TranslateArguments::expandOuterTupleInnerSingle"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
func a<b>(c: b) -> b {
}
func d<each b: Sequence>(
  e: (repeat each b), h: (repeat (each b).Element), f: (((repeat each b)) -> Int)!
) {
  d(
    e: ([], []), h: (1, ""),
    f: a { g in
      g.1.count
    })
}
