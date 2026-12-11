// {"extraArgs":["-O","-cross-module-optimization","-enable-experimental-feature","Lifetimes"],"kind":"emit-sil","original":"50a9110f","signature":"swift::SILBuilder::createLoad(swift::SILLocation, swift::SILValue, swift::LoadOwnershipQualifier)","signatureAssert":"Assertion failed: (isLoadableOrOpaque(LV->getType())), function createLoad","signatureNext":"SILCloner::visitLoadInst"}
// RUN: %target-swift-frontend -emit-sil -O -cross-module-optimization -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
class a {
  var b: Int {
    0
  }
}
class c: a {
}
class x: c {
}
protocol d {
  associatedtype e: x
  func f() -> e
}
protocol y {
  associatedtype g: d where g.e: a
  func h() -> g
}
struct i {
  var j: UInt16
  var k: UInt16
}
struct l {
  var j: UInt16
  var k: UInt16
}
struct m<n>: ~Escapable {
  var o: n
  @_lifetime(immortal)
  init(o: n) {
    self.o = o
  }
}
struct p<z: y>: ~Escapable {
  var r: i
  var s: l
  var aa: m<z.g>
  @_lifetime(copy ab)
  init(ac: i, ad: l, ab: m<z.g>) {
    r = ac
    s = ad
    aa = ab
  }
  var ab: m<z.g> {
    @_lifetime(borrow self)
    borrow {
      aa
    }
  }
}
struct t: y {
  class u: x {
  }
  struct v: d {
    func f() -> u {
      u()
    }
  }
  func h() -> some d {
    v()
  }
}
func ae<z: y>(_ q: z) -> Int {
  let af = q.h()
  let ab = m(o: af)
  var ag = p<z>(
    ac: i(j: 3, k: 7),
    ad: l(j: 3, k: 7),
    ab: ab
  )
  let w = ag.ab
  return w.o.f().b
}
@main
struct ah {
  static func main() {
    ae(t())
  }
}
