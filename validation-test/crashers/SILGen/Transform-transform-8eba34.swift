// {"kind":"emit-silgen","signature":"(anonymous namespace)::Transform::transform(swift::Lowering::ManagedValue, swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType, swift::SILType, swift::Lowering::SGFContext)","signatureNext":"Lowering::SILGenFunction::emitRValueAsOrig"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func a<b, each c>(
  d: b,
  f: repeat each c
) -> Any {
  var e: (repeat (each c, Void.Type))
  return e
}
