// {"extraArgs":["-enable-library-evolution","-experimental-skip-non-inlinable-function-bodies","-experimental-lazy-typecheck","-profile-generate"],"kind":"emit-silgen","signature":"(anonymous namespace)::MapRegionCounters::walkToExprPost(swift::Expr*)","signatureAssert":"Assertion failed: (Bits.ApplyExpr.ThrowsIsSet), function throws","signatureNext":"Traversal::doIt"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-skip-non-inlinable-function-bodies -experimental-lazy-typecheck -profile-generate %s
// REQUIRES: OS=macosx
public func g() {
}
@backDeployed(before: macOS 52.1) public func f() {
  g()
}
