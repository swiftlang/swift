// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-silgen","original":"fe89d822","signature":"swift::Lowering::ManagedValue::forBorrowedObjectRValue(swift::SILValue)","signatureAssert":"Assertion failed: (value->getType().isObject() && \"Expected borrowed rvalues to be objects\"), function forBorrowedObjectRValue","signatureNext":"emitBuiltinMarkDependence"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
func a<b, c>(
  d: b,
  base: c
) {
  Builtin.markDependence(d, base)
}
