// {"kind":"emit-sil","signature":"(anonymous namespace)::MoveOnlyAddressCheckerPImpl::performSingleCheck(swift::MarkUnresolvedNonCopyableValueInst*)","signatureAssert":"Assertion failed: (isInitialized()), function finishedInitializationOfDefs","signatureNext":"MoveOnlyAddressChecker::check"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
struct a: ~Copyable {
  func e() {
  }
}
func b<c>(d: c) {
  var f: a
  guard false else {
  }
  "\(f.e)"
}
