// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::SILBuilder::createValueMetatype(swift::SILLocation, swift::SILType, swift::SILValue)","signatureAssert":"Assertion failed: (Base->getType().isLoweringOf( getTypeExpansionContext(), getModule(), MetatypeTy.castTo<MetatypeType>().getInstanceType()) && \"value_metatype result must be formal metatype of the lowered operand \" \"type\"), function createValueMetatype","signatureNext":"SILCloner::visitValueMetatypeInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
protocol e {
  static var f: String {
    get
  }
}
protocol g {
  associatedtype q: e
  func h() -> q
}
protocol i: g {
  typealias j = q
}
protocol k {
  associatedtype l: Hashable
  typealias q = m<l>
}
protocol n {
  typealias j = m<Int>
}
protocol o: i, k, n {
}
protocol p {
}
public struct m<y: Hashable>: e {
  var a: y
  var b: y
  var c: y
  var d: y
  var aa: Set<y>
  static var f: String {
    ""
  }
}
class r<y: Hashable>: p {
  let ab: m<y>
  init(_ ab: m<y>) {
    self.ab = ab
  }
}
struct s: o {
  func h() -> m<Int> {
    m(a: 1, b: 2, c: 3, d: 4, aa: [])
  }
}
struct z: i {
  struct t: e {
    var ac: Int
    static var f: String {
      ""
    }
  }
  func h() -> some e {
    t(ac: 2)
  }
}
func ad<each y: i>(_ ae: repeat each y) -> String {
  var af = ""
  for ag in repeat each ae {
    type(of: ag.h()).f
  }
  return af
}
func ah<y>(_: y) -> String? {
  nil
}
func u(_ v: p) -> String? {
  ah(v)
}
func ai<y: o>(_ aj: y, w: y.l) -> m<Int> {
  let b = aj.h()
  return m(a: w, b: b.b, c: b.c, d: b.d, aa: [])
}
public func x() -> (String, String?, m<Int>) {
  let ab = m(a: 0, b: 0, c: 0, d: 0, aa: [])
  let ak = r(ab)
  let aj = s()
  let al = ad(z())
  let am = u(ak)
  let an = ai(aj, w: 9)
  return (al, am, an)
}
