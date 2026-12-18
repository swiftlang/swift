// {"kind":"emit-sil","signature":"swift::SILCloner<swift::BridgedClonerImpl>::visitMoveOnlyWrapperToCopyableValueInst(swift::MoveOnlyWrapperToCopyableValueInst*)","signatureAssert":"Assertion failed: (inst->getOwnershipKind() == OwnershipKind::Guaranteed), function visitMoveOnlyWrapperToCopyableValueInst","signatureNext":"SILCloner::visitBlocksDepthFirst"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
struct b {
  var a: Int
}
struct c {
  var d: b
  var e: String
}
func f<l, each g>(
  h: borrowing c,
  i: l,
  j: repeat each g
) {
  var m = 1
  func k() {
    m = h.d.a
  }
  k()
}
