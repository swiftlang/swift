// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","signature":"swift::Lowering::RValue::assignInto(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SILValue) &&","signatureAssert":"Assertion failed: (tuple.getType() == destAddr->getType().getObjectType() && \"assigned tuple doesn't match the type of its destination\"), function assignInto","signatureNext":"Lowering::PhysicalPathComponent::set"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
func b(a: inout [((), Int.Type)]) {
  a[0] = ((), Int.self)
}
