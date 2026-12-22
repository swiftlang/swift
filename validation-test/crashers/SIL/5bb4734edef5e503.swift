// {"extraArgs":["-O"],"kind":"emit-sil","original":"6c94b02b","signature":"$s9Optimizer23eliminateRedundantLoads2in7variant_Sb3SIL8FunctionC_AA0C22LoadEliminationVariantOAA0H11PassContextVtF","signatureAssert":"Assertion failed: (unexpected type mismatch), function provideValue(for:from:_:)","signatureNext":"runBridgedFunctionPass"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
// REQUIRES: swift_swift_parser
protocol a {
  associatedtype b
  func c() -> b
  func d(e: b) -> Int
}
open class f<h>: a {
  let g: Int
  init(g: Int) {
    self.g = g
  }
  func c() -> (h, Int) {
    fatalError()
  }
  func d(e: (h, Int)) -> Int {
    e.1
  }
}
public protocol i {
  associatedtype k: f<j>
  associatedtype j
  func q() -> k
}
@inline(__always)
func l<n: a>(_ m: n) -> Int {
  let e = m.c()
  let r = e
  return m.d(e: r)
}
@inline(__always)
func o(_ m: a) -> Int {
  l(m)
}
public func s<p: i>(t: p) -> Int {
  let u = t.q()
  let v = u
  return o(v)
}
