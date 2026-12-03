// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::castValueToABICompatibleType(swift::SILBuilder*, swift::SILPassManager*, swift::SILLocation, swift::SILValue, swift::SILType, swift::SILType)","signatureNext":"replaceApplySite"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
public protocol a: AnyObject {
  associatedtype b
  init(c: b)
  static func d() -> Int
  func v(_: b) throws -> Self?
}
extension a {
  func e() -> Int {
    Self.d()
  }
}
class i<b>: a {
  var f: b
  var j: [b]
  required init(c: b) {
    f = c
    j = []
  }
  class func d() -> Int {
    3
  }
  func v(_ g: b) -> Self? {
    Self(c: g)
  }
}
class h: i<String> {
}
func k<l, m>(_: l, _: inout m) -> Int {
  var w = Hasher()
  return w.finalize()
}
func n<o: a>(_ p: o.Type, _ s: o.b, _: o.b, _ ex: a) -> Int {
  let x = p.init(c: s)
  var y = ex.e()
  do {
    if let z = x.v {
    }
  }
  return y
}
public func q(zz: a) -> Int {
  n(h.self, "", "", zz)
  let r = 3
  let t =
    r
  var u = t
  return k(t, &u)
}
