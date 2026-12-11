// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-silgen","signature":"emitBuiltinCastReference(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (!fromTL.isTrivial(&SGF.F) && !toTL.isTrivial(&SGF.F) && \"expected ref type\"), function emitBuiltinCastReference","signatureNext":"CallEmission::apply"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
struct a {
}
func b<c, d>(
  e: c,
  f: a
) -> d {
  Builtin.castReference(f)
}
