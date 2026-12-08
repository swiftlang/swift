// {"extraArgs":["-sil-verify-all","-enable-experimental-feature","OnceFunctions"],"kind":"emit-sil","signature":"swift::PartialApplyInst::visitOnStackLifetimeEnds(llvm::function_ref<bool (swift::Operand*)>) const","signatureNext":"SILValueOwnershipChecker::gatherUsers"}
// RUN: not %target-swift-frontend -emit-sil -sil-verify-all -enable-experimental-feature OnceFunctions %s
// REQUIRES: swift_feature_OnceFunctions
@_transparent
func a(b: @once () -> Int32) {
  _ = consume b
}
class c {
  let f: Int32
  init() {
  }
}
func d(e: c) {
  a {
    e.f
  }
}
