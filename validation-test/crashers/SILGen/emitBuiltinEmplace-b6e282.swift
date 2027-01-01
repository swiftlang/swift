// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-silgen","signature":"emitBuiltinEmplace(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (SGF.IndirectErrorResult && \"Builtin.emplace with an indirect error must be emitted into a \" \"function that throws the same error indirectly\"), function emitBuiltinEmplace","signatureNext":"Lowering::CallEmission::applySpecializedEmitter"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
func a<b: Error>(c: b) {
  do {
    let d: Int = try Builtin.emplace { e throws(b) in
    }
  } catch {
  }
}
