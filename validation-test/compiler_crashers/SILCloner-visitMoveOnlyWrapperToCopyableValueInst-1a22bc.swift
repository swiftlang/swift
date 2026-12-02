// {"kind":"emit-sil","signature":"swift::SILCloner<(anonymous namespace)::ClosureCloner>::visitMoveOnlyWrapperToCopyableValueInst(swift::MoveOnlyWrapperToCopyableValueInst*)","signatureAssert":"Assertion failed: (inst->getOwnershipKind() == OwnershipKind::Guaranteed), function visitMoveOnlyWrapperToCopyableValueInst","signatureNext":"ClosureCloner::constructClonedFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
struct a {
  let b: Int
}
func c() {
  var d = 0
  let e = { (f: borrowing a) in
    f.b
    d
  }
}
