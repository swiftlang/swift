// {"kind":"emit-silgen","signature":"(anonymous namespace)::AccessEmitter<swift::Lowering::LValue::addMemberSubscriptComponent(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SubscriptDecl*, swift::SubstitutionMap, swift::Lowering::LValueOptions, bool, swift::Lowering::SGFAccessKind, swift::AccessStrategy, swift::CanType, swift::Lowering::PreparedArguments&&, swift::ArgumentList*, bool, std::__1::optional<swift::ActorIsolation>)::MemberSubscriptAccessEmitter, swift::SubscriptDecl>::emitUsingAccessor(swift::AccessorKind, bool)","signatureAssert":"Assertion failed: (!ActorIso), function emitUsingCoroutineAccessor","signatureNext":"Lowering::LValue::addMemberSubscriptComponent"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
@MainActor protocol a {
  @_borrowed subscript(b: Int) -> Float {
    get
  }
}
func c(d: a) async {
  await d[0]
}
