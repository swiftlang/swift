// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"41636fc3","signature":"emitEndBorrows(swift::SILValue, (anonymous namespace)::AddressLoweringState&)","signatureAssert":"Assertion failed: (!use->isLifetimeEnding() || isa<EndBorrowInst>(use->getUser())), function emitEndBorrows","signatureNext":"lowerAddress"}
// RUN: not %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
struct a {
  var b: String
}
protocol c {
  associatedtype d
  var g: d {
    borrow
  }
}
protocol e: c {
}
struct f: e {
  var g: a {
    borrow {
    }
  }
}
