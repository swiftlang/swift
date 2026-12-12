// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"cb670281","signature":"emitEndBorrows(swift::SILValue, (anonymous namespace)::AddressLoweringState&)","signatureAssert":"Assertion failed: (!use->isLifetimeEnding() || isa<EndBorrowInst>(use->getUser())), function emitEndBorrows","signatureNext":"UseRewriter::emitExtract"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
struct a<b>: ~Copyable {
  var c: b {
    _read {
    }
  }
}
struct d<e: ~Copyable, f>: ~Copyable {
  var j: e
  var g: f
  func h<i>() where e == a<i> {
    j.c
  }
}
