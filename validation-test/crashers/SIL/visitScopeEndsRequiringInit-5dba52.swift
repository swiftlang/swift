// {"kind":"emit-sil","signature":"visitScopeEndsRequiringInit(swift::MarkUnresolvedNonCopyableValueInst*, swift::DominanceInfo*, llvm::function_ref<void (swift::SILInstruction*, swift::siloptimizer::DiagnosticEmitter::ScopeRequiringFinalInit)>)","signatureAssert":"Assertion failed: (address->getType().isAddress()), function getAccessScope","signatureNext":"MoveOnlyAddressCheckerPImpl::performSingleCheck"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null %s
struct a<b: ~Copyable> {
  var d: b {
    borrow {
    }
    nonmutating mutate {
    }
  }
}
struct e: ~Copyable {
  var g: Int
}
func f(c: a<e>) {
  c.d.g = 1
}
