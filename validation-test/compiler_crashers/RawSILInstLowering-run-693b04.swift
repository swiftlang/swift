// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"b2c358fe","signature":"(anonymous namespace)::RawSILInstLowering::run()","signatureAssert":"Assertion failed: (!result->getType().isTuple() && \"insert destructure_tuple?\"), function lowerAssignOrInitInstruction","signatureNext":"SILPassManager::runPassOnFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
protocol a {
  associatedtype b
}
struct c<d> where d: a {
  class e {
    var f: d.b {
      init {
      }
      get {
      }
    }
    init(g: d.b) {
      f = g
    }
  }
}
