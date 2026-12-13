// {"kind":"emit-silgen","signature":"swift::SILType::hasAbstractionDifference(swift::SILFunctionTypeRepresentation, swift::SILType)","signatureNext":"ArgEmitter::emit"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
  associatedtype b
}
struct c: a {
  typealias b = String
}
protocol d {
  associatedtype e
  var f: e {
    get
  }
}
struct g: d {
  var f: some a {
    c()
  }
}
enum h<i> {
}
func j(
  _: inout Substring,
  _: inout h<g.e.b>,
  _: Bool
) {
}
struct k<i, l> {
  var m: h<l>
  var n: Substring
}
extension k where i == g.e, l == i.b {
  mutating func o(p: Bool) {
    j(&n, &m, p)
  }
}
