// {"extraArgs":["-default-isolation","MainActor"],"kind":"emit-silgen","original":"004f7170","signature":"(anonymous namespace)::AccessEmitter<swift::Lowering::LValue::addMemberVarComponent(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::VarDecl*, swift::SubstitutionMap, swift::Lowering::LValueOptions, bool, swift::Lowering::SGFAccessKind, swift::AccessStrategy, swift::CanType, bool, std::__1::optional<swift::ActorIsolation>)::MemberVarAccessEmitter, swift::VarDecl>::emitUsingAccessor(swift::AccessorKind, bool)","signatureAssert":"Assertion failed: (!ActorIso), function emitUsingAddressor","signatureNext":"Lowering::LValue::addMemberVarComponent"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -default-isolation MainActor %s
struct a {
}
struct b<c> {
  init(d: Int) {
  }
  var e: a {
    unsafeAddress {
    }
  }
}
func f() {
  @globalActor actor g {
    static let shared = g()
  }
  @g func h() async {
    b<a>(d: 3).e
  }
}
