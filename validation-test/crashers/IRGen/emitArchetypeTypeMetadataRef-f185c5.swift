// {"kind":"emit-irgen","signature":"swift::irgen::emitArchetypeTypeMetadataRef(swift::irgen::IRGenFunction&, swift::CanTypeWrapper<swift::ArchetypeType>, swift::irgen::DynamicMetadataRequest)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"emitDirectTypeMetadataRef"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
infix operator <+>
protocol a: Equatable {
  func b(c: Self) -> Self
}
func <+> <d>(e: d, f: d) -> d {
  e
}
protocol l {
  associatedtype g: a
  func h() -> g
}
struct i<g: a>: l {
  let j: g
  init(_ j: g) {
    self.j = j
  }
  func h() -> g {
    j
  }
}
func k<d: a>(_ j: d) -> some l {
  i(j)
}
func v<s>(
  _ y: s,
  _: Int,
  m: (s) -> s,
  x: (s, s) -> s
) -> s {
  var z = y
  return z
}
func n<d>(
  _ e: d,
  _ f: d,
  by o: (d, d) -> Bool
) -> Bool {
  o(e, f)
}
func p<t: a>(j: t) -> Bool {
  let w = k(j)
  let q = w.h()
  let r = v(
    q, 3,
    m: {
      $0.b(c: $0)
    }, x: <+>)
  let u = v(
    q, 3,
    m: {
      $0.b(c: $0)
    }, x: <+>)
  return n(r, u, by: ==)
}
