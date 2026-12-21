// {"kind":"emit-silgen","signature":"(anonymous namespace)::Transform::transform(swift::Lowering::ManagedValue, swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType, swift::SILType, swift::Lowering::SGFContext)","signatureNext":"ResultPlanner::execute"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
}
class b: a {
}
func c() -> (Int, some a) {
  (1, b())
}
func d() {
  let e: () -> Any = c
}
