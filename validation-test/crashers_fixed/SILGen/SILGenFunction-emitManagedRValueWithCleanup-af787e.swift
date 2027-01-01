// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","original":"3b0e155b","signature":"swift::Lowering::SILGenFunction::emitManagedRValueWithCleanup(swift::SILValue, swift::Lowering::TypeLowering const&)","signatureAssert":"Assertion failed: (value->getOwnershipKind() == OwnershipKind::None && \"Addresses always have any ownership\"), function forOwnedAddressRValue","signatureNext":"Lowering::SILGenFunction::getTryApplyErrorDest"}
// RUN: %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
protocol a {
  associatedtype b: AsyncSequence
  func c() -> b
}
@available(SwiftStdlib 6.0, *)
func d(e: a) {
  let f = {
    for try await g in e.c() {
    }
  }
}
