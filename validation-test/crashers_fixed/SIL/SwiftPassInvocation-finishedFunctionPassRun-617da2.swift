// {"kind":"emit-sil","original":"79baadda","signature":"swift::SwiftPassInvocation::finishedFunctionPassRun()","signatureAssert":"Assertion failed: (!function->needCompleteLifetimes() && \"didn't complete lifetimes\"), function finishedFunctionPassRun","signatureNext":"runOnFunctionRecursively"}
// RUN: %target-swift-frontend -emit-sil -verify %s
class a<b> {
  @inline(always)
  final func c<e>(_ d: (b) -> e) {
    c(d)
    // expected-warning@-1 {{function call causes an infinite recursion}}
    // expected-error@-2 2 {{inlining '@inline(always)' functions forms circular loop}}
  }
}
enum g<f> {
  case q(f, String)
  @inline(always)
  var j: Bool {
    fatalError()
  }
}
func h<l>(
  r: String,
  k: a<l>,
  s: Int
) {
  let n = g.q(k, r)
  k.c { m in // expected-note {{while inlining here}}
  }
  for _ in 0..<s {
    guard n.j else {
      continue
    }
  }
}
