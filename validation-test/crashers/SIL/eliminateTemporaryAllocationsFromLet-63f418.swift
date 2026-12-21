// {"kind":"emit-sil","signature":"swift::siloptimizer::eliminateTemporaryAllocationsFromLet(swift::MarkUnresolvedNonCopyableValueInst*)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"MoveOnlyAddressCheckerPImpl::performSingleCheck"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
protocol a {
}
protocol b: a {
}
func c() {
}
struct d: ~Copyable {
  var k: b
}
enum e: ~Copyable {
  case m
  case f(d)
}
func j(g: consuming e) {
  switch consume g {
  case .m:
    let h = c
  case .f(let i):
    var l: a = i.k
  }
}
