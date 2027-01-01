// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","original":"8d262f65","signature":"swift::Lowering::SILGenFunction::emitManagedRValueWithCleanup(swift::SILValue, swift::Lowering::TypeLowering const&)","signatureAssert":"Assertion failed: (value->getOwnershipKind() == OwnershipKind::None && \"Addresses always have any ownership\"), function forOwnedAddressRValue","signatureNext":"Lowering::SILGenFunction::getTryApplyErrorDest"}
// RUN: %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
protocol a {
  associatedtype b: Error
  func e() throws(b)
}
func c(d: a) throws {
  try d.e()
}
