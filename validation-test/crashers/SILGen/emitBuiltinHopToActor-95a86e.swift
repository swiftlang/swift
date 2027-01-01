// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-silgen","original":"b8fc93fc","signature":"emitBuiltinHopToActor(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::SGFContext)","signatureNext":"Lowering::CallEmission::applySpecializedEmitter"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
actor a {
  func b<each c>() async -> (repeat each c) {
    Builtin.hopToActor(self)
    self
  }
}
