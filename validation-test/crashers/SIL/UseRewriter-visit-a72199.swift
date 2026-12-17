// {"extraArgs":["-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","signature":"(anonymous namespace)::UseRewriter::visit(swift::SILInstruction*)","signatureNext":"UseRewriter::rewriteUse"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
struct a<b> {
  var c: b {
    init {
    }
    get {
    }
  }
  init(d: b) {
    c = d
  }
}
