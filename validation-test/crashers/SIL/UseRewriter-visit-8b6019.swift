// {"extraArgs":["-enable-sil-opaque-values","-enable-experimental-feature","MoveOnlyEnumDeinits"],"kind":"emit-sil","original":"98348034","signature":"(anonymous namespace)::UseRewriter::visit(swift::SILInstruction*)","signatureNext":"UseRewriter::rewriteUse"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values -enable-experimental-feature MoveOnlyEnumDeinits %s
// REQUIRES: swift_feature_MoveOnlyEnumDeinits
enum a<b>: ~Copyable {
  case e(b)
  consuming func c(d: Bool) {
    if d {
      discard self
    }
  }
  deinit {
  }
}
