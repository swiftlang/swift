// {"extraArgs":["-O"],"kind":"emit-irgen","original":"778919b7","signature":"swift::irgen::(anonymous namespace)::SignatureExpansion::expand(unsigned int)","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"SignatureExpansion::expandFunctionType"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -O %s
protocol a {
  func b() -> Int
}
public protocol c {
  associatedtype d
  func e() -> d
  subscript<f>(h: f) -> d {
    get
  }
}
protocol g: c, a {
}
public class j<l>: g {
  var i: l
  var n: l {
    get {
      i
    }
    set {
    }
  }
  var m = 0
  init(_ aa: l) {
    i = aa
  }
  func b() -> Int {
    m
  }
  public func e() -> l {
    i
  }
  public subscript<f>(h: f) -> l {
    i
  }
}
public struct o<p> {
  var ab: p
  var y: p {
    get {
      ab
    }
    set {
    }
  }
}
struct r<p: c> {
  let ac: () -> p.d
  let s: (Int) -> p.d
  init<z>(_: z, ad: p) {
    ac = ad.e
    s = { k in
      ad[k]
    }
  }
}
func ae(_ q: g) -> () -> Int {
  q.b
}
public struct af<p: c>: AsyncSequence {
  public struct t: AsyncIteratorProtocol {
    var ag: Int
    let n: p
    init(n: p, ah: Int) {
      self.n = n
      ag = ah
    }
    public func next() -> p.d? {
      n.e()
    }
  }
  let n: p
  let ah: Int
  init(n: p, ah: Int) {
    self.n = n
    self.ah = ah
  }
  public func makeAsyncIterator() -> t {
    t(n: n, ah: ah)
  }
}
public func ai<u>(
  aj: j<u>,
  ak: inout o<u>
) -> (
  () -> Int,
  WritableKeyPath<j<u>, u>,
  WritableKeyPath<o<u>, u>,
  KeyPath<j<u>, u>,
  AsyncFlatMapSequence<af<j<u>>, af<j<u>>>
) {
  let al = r(aj, ad: aj)
  let am = al.ac()
  let v: WritableKeyPath<j, u> = \.n
  let x: WritableKeyPath<o, u> = \.y
  let w: KeyPath<j, u> = \.[0]
  ak[keyPath: x] = am
  let an = af(n: aj, ah: 2)
  let ao = an.flatMap { ap in
    af(n: j(ap), ah: 1)
  }
  return (ae(aj), v, x, w, ao)
}
