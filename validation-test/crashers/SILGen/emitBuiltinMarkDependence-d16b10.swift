// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-silgen","signature":"emitBuiltinMarkDependence(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (md->getOwnershipKind() != OwnershipKind::Owned && \"Builtin.markDependence only works for none and guaranteed ownership\"), function emitBuiltinMarkDependence","signatureNext":"Lowering::CallEmission::applySpecializedEmitter"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
class a {
}
struct c {
  var b: a
}
func d<e>(
  borrowed: e,
  f: inout c
) {
  let g = Int.self
  Builtin.markDependence(f, g)
}
