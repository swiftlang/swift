// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"swift::lowerAddress(swift::SILPassManager*, swift::SILFunction*)","signatureAssert":"Assertion failed: (!getCallDestructure(apply) && \"replaceDirectResults deletes the destructure\"), function rewriteIndirectApply","signatureNext":"SILPassManager::runPassOnFunction"}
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
