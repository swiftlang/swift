// {"kind":"emit-silgen","signature":"(anonymous namespace)::Transform::transform(swift::Lowering::ManagedValue, swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType, swift::SILType, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (!meta.hasCleanup() && \"metatype with cleanup?!\"), function transformMetatype","signatureNext":"Lowering::SILGenFunction::emitSubstToOrigValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func a(b: borrowing ().Type) {
  b as AnyObject
}
