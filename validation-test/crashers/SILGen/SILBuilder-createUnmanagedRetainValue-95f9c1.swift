// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-silgen","signature":"swift::SILBuilder::createUnmanagedRetainValue(swift::SILLocation, swift::SILValue, swift::RefCountingInst::Atomicity)","signatureAssert":"Assertion failed: (isLoadableOrOpaque(operand->getType())), function createUnmanagedRetainValue","signatureNext":"emitBuiltinRetain"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
func c<d, e>(a: d, b: e) {
  Builtin.retain(a)
}
