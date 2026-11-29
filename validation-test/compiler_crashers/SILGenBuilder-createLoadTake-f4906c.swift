// {"extraArgs":["-module-name","main","-enable-experimental-feature","BuiltinModule","-parse-as-library"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenBuilder::createLoadTake(swift::SILLocation, swift::Lowering::ManagedValue, swift::Lowering::TypeLowering const&)","signatureNext":"emitBuiltinEmplace"}
// RUN: not --crash %target-swift-frontend -emit-silgen -module-name main -enable-experimental-feature BuiltinModule -parse-as-library %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
func a<b>() -> (b, () -> Int) {
  Builtin.emplace { c in
  }
}
