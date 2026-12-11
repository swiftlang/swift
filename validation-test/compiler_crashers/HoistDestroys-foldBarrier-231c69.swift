// {"extraArgs":["-O","-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","original":"4f372af5","signature":"(anonymous namespace)::HoistDestroys::foldBarrier(swift::SILInstruction*, swift::AccessStorage const&, (anonymous namespace)::DeinitBarriers const&)","signatureAssert":"Assertion failed: (loadee->getType().isTrivial(*load->getFunction())), function checkFoldingBarrier","signatureNext":"hoistDestroys"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
func a<b>(
  _: inout b,
  c: (inout b) -> Void
) {
  var d: () -> String
  do {
    a(&d) { e in
    }
  }
}
