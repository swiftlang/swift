// {"kind":"emit-sil","signature":"(anonymous namespace)::RawSILInstLowering::run()","signatureAssert":"Assertion failed: (b.getASTContext().hadError() && \"DI diagnoses a re-initialization without a setter\"), function lowerAssignOrInitInstruction","signatureNext":"SILPassManager::runPassOnFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null %s
func a(_: @autoclosure () -> Void) {
}
struct b {
  var c: Int {
    init {
    }
    get {
    }
  }
  init() {
    c = 1
    a(c = 2)
  }
}
