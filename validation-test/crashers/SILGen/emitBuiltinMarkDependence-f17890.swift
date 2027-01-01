// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-silgen","signature":"emitBuiltinMarkDependence(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"Lowering::CallEmission::applySpecializedEmitter"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
func a<b, c>(
  count: b,
  d: c
) {
  let e = count
  let f = e
  Builtin.markDependence((), f)
}
