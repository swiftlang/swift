// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitTransformExistential(swift::SILLocation, swift::Lowering::ManagedValue, swift::CanType, swift::CanType, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (!fromInstanceType.isAnyExistentialType()), function emitTransformExistential","signatureNext":"Transform::transform"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol c {
}
class d {
}
class e: d {
  func f(a: @escaping () -> e.Type, b: @escaping () -> (any c).Type) -> (
    () -> d.Type, () -> Any.Type
  ) {
    (a, b)
  }
}
