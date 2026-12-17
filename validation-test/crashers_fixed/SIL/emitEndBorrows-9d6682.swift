// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"emitEndBorrows(swift::SILValue, (anonymous namespace)::AddressLoweringState&)","signatureAssert":"Assertion failed: (!use->isLifetimeEnding() || isa<EndBorrowInst>(use->getUser())), function emitEndBorrows","signatureNext":"UseRewriter::emitExtract"}
// RUN: not %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
struct a<b> {
  var c: String
  var d: String {
    borrow {
    }
  }
}
struct e<f> {
  var g: f
  var h: a<Int>
  var i: String {
    borrow {
      h.d
    }
  }
}
