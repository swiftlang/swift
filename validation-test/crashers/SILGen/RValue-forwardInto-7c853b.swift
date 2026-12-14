// {"kind":"emit-silgen","signature":"swift::Lowering::RValue::forwardInto(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::Initialization*) &&","signatureAssert":"Assertion failed: (isPlusOneOrTrivial(SGF) && \"Can not forward borrowed RValues\"), function forwardInto","signatureNext":"Transform::transform"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b> {
  var c: b
}
protocol d {
  associatedtype e
  associatedtype f where f == a<e>
}
protocol g {
  associatedtype b: d
}
struct h: d {
  typealias e = (Int, String, (Error) -> Void)
}
struct i: g {
  typealias b = h
}
enum j {
  case k
}
func l(_: j) -> Int {
}
func m<n>(w: n) {
}
func o<p: g>(
  _: p.Type,
  _: p.b.f,
  _: p.b.f,
  x: Bool,
  q: (p.b.f) -> Int
) {
}
func r(
  s: j
) {
  let t = l(s)
  let v = i.b.f(
    c: (
      t, "",
      { _ in
      }
    ))
  let u = i.b.f(
    c: (
      1, "",
      { _ in
      }
    ))
  o(i.self, v, u, x: t > 0) { y in
    let w = m {
      y.c.0
    }
  }
}
