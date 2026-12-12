// {"extraArgs":["-O","-enable-testing"],"kind":"emit-sil","original":"bb58c9c9","signature":"swift::GuaranteedOwnershipExtension::transform(swift::GuaranteedOwnershipExtension::Status)","signatureNext":"AccessEnforcementOpts::run"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -enable-testing %s
protocol d {
  associatedtype e
}
protocol f: d {
  typealias g = h<e>
}
class h<i> {
  let aa: i
  init(aa: i) {
    self.aa = aa
  }
}
struct j: f {
  typealias e = Int
}
func k<l>(
  ab: h<l>
) -> () -> h<l> {
  let ac = {
    ab
  }
  return ac
}
struct m<l> {
  var n: h<l>
  subscript(o: Int, p: String) -> h<l> {
    @inline(never)
    borrow {
      n
    }
  }
  consuming func q(
    r: h<l>
  ) -> () -> m {
    let s = {
      self
    }
    self[0, ""]
    return s
  }
}
actor w<x: f> {
  var ad: m<x.g>
  var ae: [x] = []
  init(af: x.g) {
    ad = m(n: h(aa: af))
  }
  func t() -> x.g {
    ad[1, ""].aa
  }
  func y() async -> Int {
    let z = ag
    return ae.count
  }
  func ag(ah: x.g) -> () -> m<x.g> {
    let ai = h(aa: ah)
    let aj = ad
    let ak = aj.q(r: ai)
    ad = ak()
    return ak
  }
}
func u() async -> Int {
  let an = w<j>(af: h(aa: 0))
  let v = an
  let al = an.y
  async let am = an.t().aa
  let (a, b, c) = await (v, al, am)
  return c
}
