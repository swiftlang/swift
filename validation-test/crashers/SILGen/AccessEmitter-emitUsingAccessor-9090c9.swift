// {"extraArgs":["-default-isolation","MainActor"],"kind":"emit-silgen","original":"752558c6","signature":"(anonymous namespace)::AccessEmitter<swift::Lowering::LValue::addMemberSubscriptComponent(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SubscriptDecl*, swift::SubstitutionMap, swift::Lowering::LValueOptions, bool, swift::Lowering::SGFAccessKind, swift::AccessStrategy, swift::CanType, swift::Lowering::PreparedArguments&&, swift::ArgumentList*, bool, std::__1::optional<swift::ActorIsolation>)::MemberSubscriptAccessEmitter, swift::SubscriptDecl>::emitUsingAccessor(swift::AccessorKind, bool)","signatureAssert":"Assertion failed: (!ActorIso), function emitUsingBorrowMutateAccessor","signatureNext":"Lowering::LValue::addMemberSubscriptComponent"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -default-isolation MainActor %s
class a<b> {
  typealias d = a
}
protocol e {
  associatedtype f: a<b>
  associatedtype b
}
enum g<f> {
  case h(f, Int)
}
struct i<f: e> {
  init(_: a<f.b>, _: g<f.f.d>) {
  }
  subscript(j: Int) -> f {
    borrow {
    }
  }
}
actor k {
  func l<f: e>(
    m: a<f.b>
  ) async -> f {
    let n: g = .h(m, 1)
    let c = i<f>(m, n)
    c[9]
  }
}
