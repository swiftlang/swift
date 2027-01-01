// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-silgen","signature":"emitBuiltinCastReference(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (args.size() == 1 && \"castReference should be given one argument\"), function emitBuiltinCastReference","signatureNext":"Lowering::CallEmission::applySpecializedEmitter"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
func a<b, c>(
  d: (b, Int)
) -> c {
  Builtin.castReference(d)
}
