// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"swift::SILValueOwnershipChecker::checkValueWithoutLifetimeEndingUses(llvm::ArrayRef<swift::Operand*>, llvm::ArrayRef<swift::Operand*>)","signatureNext":"SILValueOwnershipChecker::checkUses"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
class a {
  let b: String
  init(b: String) {
    self.b = b
  }
}
struct d<e> {
  var f: e
  var c: a
  var g: String {
    borrow {
      c.b
    }
  }
}
