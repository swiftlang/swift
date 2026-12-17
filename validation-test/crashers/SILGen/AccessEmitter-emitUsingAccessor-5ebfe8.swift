// {"extraArgs":["-default-isolation","MainActor"],"kind":"emit-silgen","original":"7e33880a","signature":"(anonymous namespace)::AccessEmitter<swift::Lowering::LValue::addMemberVarComponent(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::VarDecl*, swift::SubstitutionMap, swift::Lowering::LValueOptions, bool, swift::Lowering::SGFAccessKind, swift::AccessStrategy, swift::CanType, bool, std::__1::optional<swift::ActorIsolation>)::MemberVarAccessEmitter, swift::VarDecl>::emitUsingAccessor(swift::AccessorKind, bool)","signatureAssert":"Assertion failed: (!ActorIso), function emitUsingBorrowMutateAccessor","signatureNext":"Lowering::LValue::addMemberVarComponent"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -default-isolation MainActor %s
struct a<b> {
  var c: b {
    borrow {
    }
  }
}
func d<e>(f: a<e>) async {
  for g in 0..<2 {
    async let h = f.c
  }
}
