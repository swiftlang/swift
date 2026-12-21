// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitManagedRValueWithCleanup(swift::SILValue, swift::Lowering::TypeLowering const&)","signatureAssert":"Assertion failed: (value->getOwnershipKind() == OwnershipKind::None && \"Addresses always have any ownership\"), function forOwnedAddressRValue","signatureNext":"Lowering::SILGenFunction::getTryApplyErrorDest"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-sil-opaque-values %s
protocol a {
  associatedtype b: Error
  func c() throws(b)
}
func d<e>(
  f: a
) -> Result<e, Error> {
  do {
    let g = f.c
  }
}
