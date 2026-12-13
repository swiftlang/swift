// {"extraArgs":["-enable-experimental-feature","Lifetimes"],"kind":"emit-sil","signature":"endLifetimeAtBoundary(swift::SILValue, swift::SSAPrunedLiveness const&, swift::OSSACompleteLifetime::Boundary, bool, swift::DeadEndBlocks&)","signatureNext":"OSSACompleteLifetime::analyzeAndUpdateLifetime"}
// RUN: %target-swift-frontend -emit-sil -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
func a(_: Int) throws {
}
struct b {
  var c: [Int]
}
@available(SwiftStdlib 6.3, *)
func d(e: inout b, g: Int) throws {
  var f = e.c.mutableSpan
  try a(f.count)
  (0..<g).map {
    $0
  }.span
}
