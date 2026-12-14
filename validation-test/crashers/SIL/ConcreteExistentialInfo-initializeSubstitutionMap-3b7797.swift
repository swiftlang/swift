// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::ConcreteExistentialInfo::initializeSubstitutionMap(llvm::ArrayRef<swift::ProtocolConformanceRef>, swift::SILModule*)","signatureNext":"ConcreteExistentialInfo::ConcreteExistentialInfo"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
protocol a {
  associatedtype b: a
}
protocol c: a {
}
protocol d<b> {
  associatedtype b: a
  associatedtype e
  func f(_: b) -> e
  func g(_: b.b.b) -> e
}
struct h<i>: c {
  typealias b = h<h>
}
struct j<i: a, e>: d {
  let k: (Any) -> e
  func f(_ l: i) -> e {
    k(l)
  }
  func g(_ l: i.b.b) -> e {
    k(l)
  }
}
class o<i> {
  let m: i
  init(_ m: i) {
    self.m = m
  }
}
func n<i: a>(
  t: AnyObject,
  u: d<h<Int>>,
  _: i.Type
) -> (o<i.b>) -> Any {
  func v(w: o<i.b>) -> Any {
    let p = u.g(h())
    return p
  }
  return v
}
public func s() -> Any {
  let x = j<h<Int>, o> { q in
    o(0)
  }
  let t = o(0)
  let y = n(t: t, u: x, h<Int>.self)
  let r = y(o(h()))
  return r
}
