// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"emitEndBorrows(swift::SILValue, (anonymous namespace)::AddressLoweringState&)","signatureAssert":"Assertion failed: (!use->isLifetimeEnding() || isa<EndBorrowInst>(use->getUser())), function emitEndBorrows","signatureNext":"lowerAddress"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
struct a {
  var b: String
  var c: a {
    borrow {
      c
    }
  }
}
