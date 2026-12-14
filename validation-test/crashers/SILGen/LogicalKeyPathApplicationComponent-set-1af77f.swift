// {"kind":"emit-silgen","signature":"(anonymous namespace)::LogicalKeyPathApplicationComponent::set(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ArgumentSource&&, swift::Lowering::ManagedValue) &&","signatureAssert":"Assertion failed: (base.isLValue()), function set","signatureNext":"Lowering::SILGenFunction::emitAssignToLValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
  associatedtype b
}
func c<d: a>(e: inout MutableSpan<d>, f: WritableKeyPath<d, d.b>, g: d.b) {
  for h in e.indices {
    e[h][keyPath: f] = g
  }
}
