// {"kind":"emit-silgen","signature":"(anonymous namespace)::Transform::transform(swift::Lowering::ManagedValue, swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType, swift::SILType, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (inputOrigType.matchesTuple(outputSubstType)), function transformTuple","signatureNext":"Lowering::ManagedValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
}
struct b<c> {
  struct d {
  }
}
struct e<f> {
  var g: f
}
class h {
}
class i: h {
}
@available(SwiftStdlib 6.0, *)
struct j<k, each l> {
  var ag: (Int, Double)
  var m: (e<k>, Int)
  var n: (k, e<k>, UInt8)
  var o: (k, Int, e<k>, Double)
  var p: () -> Void
  var q: () -> Void
  var r: (k) -> e<k>
  var t: Substring.Type
  var v: k.Type
  var z: a.Type
  var aa: h
  var ab: (repeat each l)
}
@available(SwiftStdlib 6.0, *)
func w<k, each x>(
  _: k,
  _: k.Type,
  _: repeat each x,
  ac: repeat () -> each x
) -> (repeat (() -> each x, Int))? {
}
@available(SwiftStdlib 6.0, *)
func y<k, each l>(
  ad: k,
  ae: a.Type,
  u: repeat each l
) {
  let s = e(g: ad)
  j(
    ag: (1, 2.5),
    m: (s, 3),
    n: (ad, s, 4),
    o: (ad, 5, s, 6.5),
    p: {
    },
    q: {
    },
    r: {
      e(g: $0)
    },
    t: Substring.self,
    v: k.self,
    z: ae,
    aa: i(),
    ab: 0
  )
  let af = b<UInt16>.d()
  w(
    af, b.d.self, 1, true,
    ac: {
      1
    },
    {
      true
    })
}
