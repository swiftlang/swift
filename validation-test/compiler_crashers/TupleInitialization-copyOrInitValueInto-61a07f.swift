// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","original":"a92782d3","signature":"swift::Lowering::TupleInitialization::copyOrInitValueInto(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ManagedValue, bool)","signatureAssert":"Assertion failed: (!containsPackExpansion), function copyOrInitValueInto","signatureNext":"ScalarResultPlan::finish"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-sil-opaque-values %s
protocol a {
  associatedtype b
  associatedtype c
}
struct d {
  func e<each f: a>(
    h: repeat each f,
    i: repeat (each f).b
  ) -> (repeat ((each f).c, Bool)) {
  }
  func g<each f: a>(
    h: repeat each f,
    i: repeat (each f).b
  ) async -> (repeat ((each f).c, Bool)) {
    await withTaskCancellationHandler {
      e(
        h: repeat each h,
        i: repeat each i
      )
    } onCancel: {
    }
  }
}
