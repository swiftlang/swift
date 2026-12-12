// {"kind":"emit-sil","original":"259ca633","signature":"(anonymous namespace)::MoveOnlyAddressCheckerPImpl::performSingleCheck(swift::MarkUnresolvedNonCopyableValueInst*)","signatureNext":"MoveOnlyAddressChecker::check"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
struct a {
  var b: () -> Void
  var c: Int
  consuming func d() -> a {
    do {
      let e = d
      c = 0
    }
    return self
  }
}
