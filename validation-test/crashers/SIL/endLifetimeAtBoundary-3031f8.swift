// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"52f6ddd7","signature":"endLifetimeAtBoundary(swift::SILValue, swift::SSAPrunedLiveness const&, swift::OSSACompleteLifetime::Boundary, bool, swift::DeadEndBlocks&)","signatureNext":"OSSACompleteLifetime::analyzeAndUpdateLifetime"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
@available(SwiftStdlib 6.2, *)
struct a {
  struct b {
    var c: InlineArray<8, b>
    var g = 0
    consuming func d() {
      for e in 0..<g {
        if let f = c[e] {
        }
      }
    }
  }
}
