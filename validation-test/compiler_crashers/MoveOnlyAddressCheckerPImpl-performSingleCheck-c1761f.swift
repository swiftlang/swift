// {"kind":"emit-sil","signature":"(anonymous namespace)::MoveOnlyAddressCheckerPImpl::performSingleCheck(swift::MarkUnresolvedNonCopyableValueInst*)","signatureAssert":"Assertion failed: (hadAnyErrorUsers == emittedDiagnostic), function compute","signatureNext":"MoveOnlyAddressChecker::check"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
struct a {
  func b<c>(
    d: consuming c
  ) {
    var e = d
    var f = 0
    repeat {
      let g = d
      d = g
    } while f < 2
  }
}
