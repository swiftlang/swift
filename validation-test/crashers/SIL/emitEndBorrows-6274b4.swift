// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"emitEndBorrows(swift::SILValue, (anonymous namespace)::AddressLoweringState&)","signatureAssert":"Assertion failed: (!use->isLifetimeEnding() || isa<EndBorrowInst>(use->getUser())), function emitEndBorrows","signatureNext":"lowerAddress"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
struct a<b> {
  var c: b
  var d: b {
    borrow {
      c
    }
  }
}
struct e {
  var f: a<String>
  var g: String {
    borrow {
      f.d
    }
  }
}
