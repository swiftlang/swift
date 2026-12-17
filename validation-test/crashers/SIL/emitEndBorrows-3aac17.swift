// {"extraArgs":["-enable-sil-opaque-values","-sil-verify-all"],"kind":"emit-sil","signature":"emitEndBorrows(swift::SILValue, (anonymous namespace)::AddressLoweringState&)","signatureAssert":"Assertion failed: (!use->isLifetimeEnding() || isa<EndBorrowInst>(use->getUser())), function emitEndBorrows","signatureNext":"lowerAddress"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -sil-verify-all %s
@available(SwiftStdlib 6.2, *)
struct a {
  var b: InlineArray<1, String>
  var c: String {
    borrow {
      b[0]
    }
  }
}
