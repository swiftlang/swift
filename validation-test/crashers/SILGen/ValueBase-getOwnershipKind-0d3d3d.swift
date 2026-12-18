// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","original":"32f869e6","signature":"swift::ValueBase::getOwnershipKind() const","signatureAssert":"Assertion failed: (!I->getType().isTrivial(*I->getFunction())), function visitEnumInst","signatureNext":"Lowering::ManagedValue::forRValueWithoutOwnership"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
@available(SwiftStdlib 6.2, *)
enum a<let b: Int> {
  case c
  func d() -> InlineArray<b, UInt8>? {
    switch self {
    case let e:
      nil
    }
  }
}
