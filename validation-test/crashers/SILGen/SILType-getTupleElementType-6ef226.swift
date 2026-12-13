// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-silgen","signature":"swift::SILType::getTupleElementType(long) const","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ExplodeTupleValue::visitObjectTupleType"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
func a<b, c>(
  count: Int,
  d: b,
  e: c
) {
  let f = count
  let g = f
  let h = Builtin.addressOfBorrow(d)
  let i = Builtin.globalStringTablePointer
  Builtin.markDependence((h, i), g)
}
