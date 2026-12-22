// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"f0f60516","signature":"ReturnRewriter::rewriteReturnBorrow(swift::ReturnBorrowInst*)","signatureAssert":"Assertion failed: (pass.loweredFnConv.hasGuaranteedAddressResult() && \"return_borrow requires a @guaranteed_address result\"), function rewriteReturnBorrow","signatureNext":"ReturnRewriter::rewriteReturns"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
class a<b> {
}
protocol c {
  var d: a<Int> {
    borrow
    mutate
  }
}
protocol e: c {
}
class f: e {
  var d: a<Int> {
    borrow {
    }
    mutate {
    }
  }
}
