// {"extraArgs":["-enable-experimental-feature","Lifetimes"],"kind":"emit-silgen","signature":"(anonymous namespace)::ExpanderBase<(anonymous namespace)::TranslateArguments, (anonymous namespace)::ParamInfo>::expand(swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType)","signatureAssert":"Assertion failed: (!isFinished()), function claimNext","signatureNext":"TranslateArguments::expandParam"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
struct a<b> {
}
struct c: ~Escapable {
}
protocol d {
  @_lifetime(e) func f<b>(h: a<b>, e: (Int, b, b)) -> c
}
struct g: d {
  @_lifetime(e) func f<b>(h: a<b>, e: (Int, b, b)) -> c {
  }
}
