// {"extraArgs":["-enable-experimental-feature","Lifetimes"],"kind":"emit-sil","signature":"swift::SILCloner<swift::BridgedTypeSubstClonerImpl>::visitMoveOnlyWrapperToCopyableValueInst(swift::MoveOnlyWrapperToCopyableValueInst*)","signatureAssert":"Assertion failed: (inst->getOwnershipKind() == OwnershipKind::Guaranteed), function visitMoveOnlyWrapperToCopyableValueInst","signatureNext":"SILCloner::visitBlocksDepthFirst"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
struct a<b>: ~Escapable {
  var c: Int
}
func d<b>(e: borrowing a<b>) {
  var g = 1
  func f() {
    g + e.c
  }
  f()
}
