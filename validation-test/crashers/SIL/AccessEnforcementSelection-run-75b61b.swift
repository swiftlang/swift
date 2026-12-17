// {"kind":"emit-sil","original":"76d3336b","signature":"(anonymous namespace)::AccessEnforcementSelection::run()","signatureAssert":"Assertion failed: (!captureCallee->isDefinition() && \"function set is not closed under scope edges\"), function recordScope","signatureNext":"SILPassManager::runTransformBody"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
class a {
  struct b {
    var c: Int
    mutating func d(e: a) {
      func f(h: a, g: Int = c) {
      }
      f(h: e)
    }
  }
}
