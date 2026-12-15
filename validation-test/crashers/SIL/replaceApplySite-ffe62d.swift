// {"extraArgs":["-O"],"kind":"emit-sil","signature":"replaceApplySite(swift::SILBuilder&, swift::SILPassManager*, swift::SILLocation, swift::ApplySite, swift::SILValue, swift::SubstitutionMap, llvm::ArrayRef<swift::SILValue>, swift::SILFunctionConventions, llvm::ArrayRef<swift::SILValue>, swift::SILValue)","signatureNext":"tryDevirtualizeWitnessMethod"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
protocol a {
}
protocol b {
}
class c: b {
  let e: Int
  init(e: Int) {
    self.e = e
  }
}
class f: c {
}
struct g<h> {
  let i: h
  init(_ i: h) {
    self.i = i
  }
}
protocol j {
  associatedtype k
  associatedtype l: c where k == g<l>
  var v: k {
    get
  }
}
struct m<h: c>: j {
  let v: g<h>
  init(_ i: h) {
    v = g(i)
  }
}
@inline(__always)
func n<o: j>(_ d: o) {
  d.v
}
func t<each p>(y: repeat each p) -> [String] {
  var q: [String] = []
  return q
}
actor r {
  init(y: [a], z: b) {
  }
  func s(_ d: j) {
    n(d)
  }
}
public func u() async -> [String] {
  let w = f(e: 2)
  let v = m(w)
  let x = r(y: [], z: w)
  await x.s(v)
  return []
}
