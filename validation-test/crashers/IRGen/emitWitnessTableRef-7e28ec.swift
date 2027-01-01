// {"extraArgs":["-O"],"kind":"emit-irgen","original":"01cbfb66","primaryIdx":1,"signature":"swift::irgen::emitWitnessTableRef(swift::irgen::IRGenFunction&, swift::CanType, llvm::Value**, swift::ProtocolConformanceRef)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"emitWitnessTableForLoweredCallee","splits":[262]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -O %t/main.swift -primary-file %t/x1.swift
//--- main.swift
protocol q {
  associatedtype a: q
  var r: Int {
    get
  }
  func s() -> a
}
extension Int: q {
}
struct t<b, c> {
  init(_: b, _: c)
}
extension t: q where b: q {
  typealias a = b
}
protocol u {
  associatedtype d
  associatedtype v: q
  func w(_: d) -> v
}
//--- x1.swift
struct a: u {
  func w(_ b: Int) -> some q {
    let c = b
    let x = t(c, c)
    return x
  }
}
struct d<e> {
  var f: e
  init(_ f: e) {
    self.f = f
  }
  func g<h: u>(i: h) where h.v == e {
    f.r
  }
}
func j(y: Int) -> Int {
  let k = a()
  var z = d(k.w(0))
  for _ in 0..<y {
    z.g(i: k)
  }
  return z.f.s().r
}
func l(b: Int) -> Int {
  let p = a()
  let m = p.w(b)
  let n = m
  let o = n.s()
  return o.r
}
