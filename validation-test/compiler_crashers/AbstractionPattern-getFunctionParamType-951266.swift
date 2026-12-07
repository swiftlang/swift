// {"kind":"emit-silgen","signature":"swift::Lowering::AbstractionPattern::getFunctionParamType(unsigned int) const","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"Lowering::AbstractionPattern::getLoweredParamIndex"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
  associatedtype b
}
struct c {
  let d: Int
}
struct e {
  let f: String
}
struct g: a {
  typealias b = c
}
struct h: a {
  typealias b = e
}
actor i {
}
@available(SwiftStdlib 6.0, *)
struct j<k> {
  struct l<each r: a> {
    let t: (repeat (each r).b)
  }
}
@available(SwiftStdlib 6.0, *)
extension j where k == i {
  static let m = i()
}
@available(SwiftStdlib 6.0, *)
func n<each o, each p>(
  s: repeat each o,
  q: repeat each p,
  u: isolated i
) {
}
@available(SwiftStdlib 6.0, *)
func w() async {
  let v = j<i>.l<g, h>(
    t: (c(d: 2), e(f: ""))
  )
  await n(
    s: 0, 0,
    v, v,
    u: j.m
  )
}
