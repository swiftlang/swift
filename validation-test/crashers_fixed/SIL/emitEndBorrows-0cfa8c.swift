// {"extraArgs":["-enable-sil-opaque-values","-enable-library-evolution"],"kind":"emit-sil","original":"2491acf0","signature":"emitEndBorrows(swift::SILValue, (anonymous namespace)::AddressLoweringState&)","signatureAssert":"Assertion failed: (!use->isLifetimeEnding() || isa<EndBorrowInst>(use->getUser())), function emitEndBorrows","signatureNext":"lowerAddress"}
// RUN: %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -enable-library-evolution %s
public
  struct a: ~Copyable
{
  var b: a {
    borrow {
      b
    }
  }
}
