// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"swift::SILInstruction::verifyOperandOwnership(swift::SILAddressConventions*) const","signatureNext":"SILBuilder::insertImpl"}
// RUN: not %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
struct a: ~Copyable {
}
struct b: ~Copyable {
  var c: a
  var d: a
  var e: Int {
    @storageRestrictions(initializes: c, d)
    init {
    }
    get {
    }
  }
}
func f() {
  b(e: 1)
}
