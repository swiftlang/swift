// {"kind":"emit-silgen","original":"d74f2484","signature":"(anonymous namespace)::AccessEmitter<swift::Lowering::LValue::addNonMemberVarComponent(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::VarDecl*, swift::SubstitutionMap, swift::Lowering::LValueOptions, swift::Lowering::SGFAccessKind, swift::AccessStrategy, swift::CanType, std::__1::optional<swift::ActorIsolation>)::NonMemberVarAccessEmitter, swift::VarDecl>::emitUsingStrategy(swift::AccessStrategy)","signatureNext":"emitLValueForNonMemberVarDecl"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
@propertyWrapper
struct a<b> {
  var wrappedValue: b
  var projectedValue: Int
  init(wrappedValue: b) {
  }
}
func c(@a d: Int) {
}
