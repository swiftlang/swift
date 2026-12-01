// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::InFlightSubstitution::lookupConformance(swift::Type, swift::ProtocolDecl*, unsigned int)","signatureAssert":"Assertion failed: (iter != ExistentialConformances.end() && \"missing conformance\"), function operator()","signatureNext":"SubstitutionMap::get"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
protocol a {
}
protocol b: ~Copyable {
  func c() -> Int
}
struct e: a {
}
struct f: a {
}
enum q: a {
  case g
  case t
  func h(u: Int) -> Int {
    switch self {
    case .g: u
    case .t: u
    }
  }
}
struct i: b {
  var j: Int
  func c() -> Int {
    j
  }
  func k(d: Int) -> Int {
    let l = d
    return l
  }
}
func r(
  _: inout a,
  _: a.Type,
  _: Any,
  _ m: b,
  _: a
) -> Int {
  m.c()
}
public func n(o: Int, p: Int) -> Int {
  var s: a = q.g
  var v = r(&s, f.self, o, i(j: p), e())
  return v
}
