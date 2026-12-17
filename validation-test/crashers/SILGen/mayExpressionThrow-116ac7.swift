// {"extraArgs":["-enable-library-evolution","-experimental-skip-non-inlinable-function-bodies","-experimental-lazy-typecheck","-profile-generate"],"kind":"emit-silgen","signature":"(anonymous namespace)::mayExpressionThrow(swift::Expr const*)","signatureAssert":"Assertion failed: (hasDecl() && \"No subscript declaration known!\"), function getDecl","signatureNext":"MapRegionCounters::walkToExprPost"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-skip-non-inlinable-function-bodies -experimental-lazy-typecheck -profile-generate %s
// REQUIRES: OS=macosx
public struct a {
  public subscript() -> Int {
    0
  }
  @backDeployed(before: macOS 52.1) public var v: Int {
    self[]
  }
}
