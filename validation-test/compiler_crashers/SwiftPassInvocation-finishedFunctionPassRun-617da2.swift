// {"kind":"emit-sil","original":"79baadda","signature":"swift::SwiftPassInvocation::finishedFunctionPassRun()","signatureAssert":"Assertion failed: (!function->needCompleteLifetimes() && \"didn't complete lifetimes\"), function finishedFunctionPassRun","signatureNext":"runOnFunctionRecursively"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
class a<b> {
  @inline(always)
  final func c<e>(_ d: (b) -> e) {
    c(d)
  }
}
enum g<f> {
  case q(f, String)
  @inline(always)
  var j: Bool {
  }
}
func h<l>(
  r: String,
  k: a<l>,
  s: Int
) {
  var n = g.q(k, r)
  k.c { m in
  }
  for i in 0..<s {
    guard n.j else {
    }
  }
}
