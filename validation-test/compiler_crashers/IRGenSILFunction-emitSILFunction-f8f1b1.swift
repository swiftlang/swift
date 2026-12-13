// {"extraArgs":["-O"],"kind":"emit-irgen","signature":"(anonymous namespace)::IRGenSILFunction::emitSILFunction()","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"IRGenModule::emitSILFunction"}
// RUN: not --crash %target-swift-frontend -emit-irgen -O %s
protocol a {
}
protocol b {
}
protocol c {
  associatedtype d
  var e: d {
    get
  }
}
protocol f {
  associatedtype d
}
struct g: b {
}
struct i: c {
  var e: some b {
    g()
  }
}
extension f where d == i.d {
  @inline(never)
  func aa(j: d) -> d {
    j
  }
}
struct k: f {
  typealias d = i.d
}
struct l<m> {
  let ab: a
  let e: m
  let ac: Int
}
class n: a {
}
func ah<o, ai>(
  _: o,
  _: ai,
  p: AnyObject
) -> Int {
  let aj = 0
  let ad = (
    aj, ac: 2
  )
  return ad.ac
}
func q<r: f>(
  _ ak: r,
  e: r.d
) -> () -> Bool where r.d == i.d {
  let al = n()
  let am = ak.aa
  let an = l(ab: al, e: am, ac: 7)
  let ao = (ad: an, al)
  let ap: () -> Bool = {
    guard let h = ao else {
      return false
    }
    return h.ad.ac == 7
  }
  return ap
}
public func aq() -> (Int, Bool) {
  let at = 0
  let al = n()
  let ac = ah(at, at, p: al)
  let ar = q(k(), e: i().e)
  return (ac, ar())
}
