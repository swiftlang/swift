// {"extraArgs":["-enable-upcoming-feature","NonisolatedNonsendingByDefault"],"kind":"emit-silgen","original":"bb59a95c","signature":"(anonymous namespace)::AccessEmitter<swift::Lowering::LValue::addMemberSubscriptComponent(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SubscriptDecl*, swift::SubstitutionMap, swift::Lowering::LValueOptions, bool, swift::Lowering::SGFAccessKind, swift::AccessStrategy, swift::CanType, swift::Lowering::PreparedArguments&&, swift::ArgumentList*, bool, std::__1::optional<swift::ActorIsolation>)::MemberSubscriptAccessEmitter, swift::SubscriptDecl>::emitUsingAccessor(swift::AccessorKind, bool)","signatureAssert":"Assertion failed: (!ActorIso), function emitUsingAddressor","signatureNext":"Lowering::LValue::addMemberSubscriptComponent"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-upcoming-feature NonisolatedNonsendingByDefault %s
// REQUIRES: swift_feature_NonisolatedNonsendingByDefault
protocol a {
  associatedtype b
  func c() async -> b
}
@MainActor
struct d: a {
  subscript() -> d {
    unsafeAddress {
    }
  }
  func c() async {
    await self[]
  }
}
