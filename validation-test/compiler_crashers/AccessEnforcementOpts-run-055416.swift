// {"extraArgs":["-O","-parse-as-library","-module-name","main"],"kind":"emit-sil","signature":"(anonymous namespace)::AccessEnforcementOpts::run()","signatureAssert":"Assertion failed: (accessKind == SILAccessKind::Read || accessKind == SILAccessKind::Modify && \"uninitialized info\"), function mergeFrom","signatureNext":"SILPassManager::runPassOnFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -parse-as-library -module-name main %s
struct a: ~Copyable {
  var b: Int
  consuming func c() {
  }
}
func f(j: () -> Int) -> Int {
  j()
}
func d(e: Int) -> Int {
  var h = a(b: e)
  let g = {
    0
    h
  }
  return f {
    h.c()
    h = a(b: 2)
    return h.b
  }
}
@main
struct i {
  static func main() {
    d(e: Int())
  }
}
