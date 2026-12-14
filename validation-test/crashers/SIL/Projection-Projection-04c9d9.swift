// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::Projection::Projection(swift::SingleValueInstruction*)","signatureAssert":"Assertion failed: (s), function getParentDecl","signatureNext":"CanonicalizeInstruction::canonicalize"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
protocol a {
  associatedtype b
  var c: Int {
    get
  }
  func u() -> b
}
struct d: a {
  let c: Int
  func u() {
  }
}
protocol e {
  associatedtype f: a
  var h: f {
    get
  }
}
struct g: e {
  let i: Int
  var h: some a {
    d(c: i)
  }
}
@available(SwiftStdlib 6.0, *)
struct k<each l> {
  init(_: repeat each l) {
  }
}
func m<n: a>(_ j: n, z: inout Int) {
  let v = j.c
  [v]
}
@available(SwiftStdlib 6.0, *)
func o<each p: e>(_ v: repeat each p) -> Int {
  var t = 0
  repeat m((each v).h, z: &t)
  return t
}
@available(SwiftStdlib 6.0, *)
func q<each p: e, each r>(
  w: repeat each p,
  x: repeat each r
) -> (Int, repeat k<(each p).f, repeat each r>) {
  let y = o()
  let z = (repeat k((each w).h, repeat each x))
  return (y, repeat each z)
}
@available(SwiftStdlib 6.0, *)
public func s(i: Int) -> Int {
  let w = g(i: i)
  let x = g(i: 1)
  var t = o(w, x)
  return t
}
