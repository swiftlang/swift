// {"extraArgs":["-O"],"kind":"emit-sil","signature":"(anonymous namespace)::AccessPathDefUseTraversal::visitUses()","signatureAssert":"Assertion failed: (isa<UncheckedEnumDataAddrInstBase>(addrOper->get())), function visitSingleValueUser","signatureNext":"visitAccessPathUses"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
// REQUIRES: OS=macosx
open class a<b> {
  class func c() -> Int {
    4
  }
  var d: b?
  func e() async -> b {
    fatalError()
  }
}
public class f: a<Mirror> {
}
struct g {
  var h: Mirror
  var i: Int
  init(r: Any, j: Int) {
    h = Mirror(reflecting: r)
    i = j
  }
}
enum k {
  case s
  case l(Mirror, Int)
  indirect case t(k, g, k)
}
public func m(n: f, o: Any) async -> Int {
  var r = g(r: o, j: 2)
  let u = n.d
  let v = f.c()
  let w = await n.e()
  let p: k = .t(.l(w, v), r, .s)
  switch p {
  case .t(_, let q, _):
    return q.i + u.map {
      $0.children.count
    }!
  default:
    return 0
  }
}
