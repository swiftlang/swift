// {"extraArgs":["-default-isolation","MainActor"],"kind":"emit-silgen","original":"df1e0345","signature":"(anonymous namespace)::AccessEmitter<swift::Lowering::LValue::addMemberVarComponent(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::VarDecl*, swift::SubstitutionMap, swift::Lowering::LValueOptions, bool, swift::Lowering::SGFAccessKind, swift::AccessStrategy, swift::CanType, bool, std::__1::optional<swift::ActorIsolation>)::MemberVarAccessEmitter, swift::VarDecl>::emitUsingStrategy(swift::AccessStrategy)","signatureAssert":"Assertion failed: (!ActorIso), function emitUsingMaterialization","signatureNext":"Lowering::LValue::addMemberVarComponent"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -default-isolation MainActor %s
enum a<b> {
  var c: Int {
    get {
    }
    set {
    }
  }
}
protocol d {
  associatedtype e
  typealias f = e
}
protocol g: d {
}
struct h {
  var i: h {
    get {
    }
    set {
    }
  }
}
class j<k: g> {
  func l(
    m: inout k,
    q: WritableKeyPath<k, k.f>
  ) async -> k.e {
  }
  func n(
    m: inout h,
    o: WritableKeyPath<h, a<Int>>
  ) async {
  }
}
class p<k: g>: j<k> {
  override func l(
    m: inout k,
    q: WritableKeyPath<k, k.f>
  ) async -> k.e {
  }
  override nonisolated func n(
    m r: inout h,
    o: WritableKeyPath<h, a<Int>>
  ) async {
    r.i[keyPath: o].c = 9
  }
}
