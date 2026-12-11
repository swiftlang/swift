// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenBuilder::createLoadTake(swift::SILLocation, swift::Lowering::ManagedValue, swift::Lowering::TypeLowering const&)","signatureNext":"emitBuiltinEmplace"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
func a<b>() -> (b, () -> Int) {
  Builtin.emplace { c in
  }
}
