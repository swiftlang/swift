// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"32f869e6","signature":"swift::ValueBase::getOwnershipKind() const","signatureAssert":"Assertion failed: (!I->getType().isTrivial(*I->getFunction())), function visitEnumInst","signatureNext":"Lowering::ManagedValue::forRValueWithoutOwnership"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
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
