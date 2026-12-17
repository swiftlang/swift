// {"extraArgs":["-enable-sil-opaque-values","-sil-verify-all"],"kind":"emit-sil","signature":"swift::SILValueOwnershipChecker::checkValueWithoutLifetimeEndingUses(llvm::ArrayRef<swift::Operand*>, llvm::ArrayRef<swift::Operand*>)","signatureNext":"SILValueOwnershipChecker::checkUses"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -sil-verify-all %s
struct a<b> {
  var c: b
  var d: String
  var e: String {
    borrow {
      d
    }
  }
}
