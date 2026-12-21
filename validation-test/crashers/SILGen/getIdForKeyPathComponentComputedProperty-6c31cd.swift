// {"kind":"emit-silgen","signature":"getIdForKeyPathComponentComputedProperty(swift::Lowering::SILGenModule&, swift::AbstractStorageDecl*, swift::ResilienceExpansion, swift::AccessStrategy)","signatureAssert":"Assertion failed: (storage->requiresOpaqueYieldingBorrowCoroutine()), function getRepresentativeAccessorForKeyPath","signatureNext":"Lowering::SILGenModule::emitKeyPathComponentForDecl"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b> {
  var c: b {
    borrow {
    }
    mutate {
    }
  }
}
func d<b>(f: b) {
  let e: WritableKeyPath<a, Bool> = \.c
}
