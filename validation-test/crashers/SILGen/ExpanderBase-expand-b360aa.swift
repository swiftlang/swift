// {"kind":"emit-silgen","original":"914c33e1","signature":"(anonymous namespace)::ExpanderBase<(anonymous namespace)::ResultPlanner, (anonymous namespace)::IndirectSlot>::expand(swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType)","signatureAssert":"Assertion failed: (outerSubstType->isAny() || outerSubstType->getOptionalObjectType()), function expand","signatureNext":"ResultPlanner::plan"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
func a<b>(_: (b) -> Sendable) {
  a(c)
}
func c() {
}
