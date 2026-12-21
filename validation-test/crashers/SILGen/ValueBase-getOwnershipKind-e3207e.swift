// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","original":"32f869e6","signature":"swift::ValueBase::getOwnershipKind() const","signatureAssert":"Assertion failed: (!I->getType().isTrivial(*I->getFunction())), function visitEnumInst","signatureNext":"Lowering::SILGenBuilder::createEnum"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
@available(SwiftStdlib 6.2, *)
enum a<let b: Int> {
  case c(InlineArray<b, UInt8>)
  case d
  case g
  case e
  func f() -> InlineArray<b, UInt8>? {
    switch self {
    case .c(let h):
      return h
    case .d:
      0
    case .g, .e:
      return nil
    }
  }
}
