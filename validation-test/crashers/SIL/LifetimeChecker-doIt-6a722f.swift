// {"kind":"emit-sil","original":"b00ccfd4","signature":"(anonymous namespace)::LifetimeChecker::doIt()","signatureAssert":"Assertion failed: (Ptr && \"Pointer wasn't checked for null!\"), function get","signatureNext":"DefiniteInitialization::run"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
struct a<b, c> where b == Int {
  class d {
    var e: b {
      init {
      }
      get {
      }
      set {
      }
    }
    var f: c
    init(f: c) {
      e = 0
      e = 0
      self.f = f
    }
  }
}
