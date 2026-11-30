// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-silgen","original":"b8fc93fc","signature":"swift::Lowering::SILGenFunction::emitHopToActorValue(swift::SILLocation, swift::Lowering::ManagedValue)","signatureNext":"emitBuiltinHopToActor"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
actor a {
  func b<each c>() -> (repeat each c) {
    Builtin.hopToActor(self)
    self
  }
}
