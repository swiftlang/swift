// {"kind":"emit-silgen","signature":"(anonymous namespace)::AccessEmitter<swift::Lowering::LValue::addNonMemberVarComponent(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::VarDecl*, swift::SubstitutionMap, swift::Lowering::LValueOptions, swift::Lowering::SGFAccessKind, swift::AccessStrategy, swift::CanType, std::__1::optional<swift::ActorIsolation>)::NonMemberVarAccessEmitter, swift::VarDecl>::emitUsingAccessor(swift::AccessorKind, bool)","signatureAssert":"Assertion failed: (!ActorIso), function emitUsingCoroutineAccessor","signatureNext":"emitLValueForNonMemberVarDecl"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
@MainActor var a: Int {
  _read {
  }
  _modify {
  }
}
async {
  await a
}
