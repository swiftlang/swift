// {"kind":"emit-silgen","signature":"(anonymous namespace)::GetterSetterComponent::set(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ArgumentSource&&, swift::Lowering::ManagedValue) &&","signatureAssert":"Assertion failed: (!ActorIso && \"no support for cross-actor set operations\"), function set","signatureNext":"Lowering::SILGenFunction::emitAssignToLValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
@globalActor actor a {
  static let shared = a()
}
@preconcurrency @MainActor protocol b {
  var d: Int {
    get
    set
  }
}
@a func g(h: inout any b) async {
  (h.d, _) = (0, 0)
}
