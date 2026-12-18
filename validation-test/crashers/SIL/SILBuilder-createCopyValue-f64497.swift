// {"extraArgs":["-O","-package-name","Pkg"],"kind":"emit-sil","original":"2b9ddfe6","signature":"swift::SILBuilder::createCopyValue(swift::SILLocation, swift::SILValue)","signatureAssert":"Assertion failed: ((getFunction().getFunctionStage() == SILStage::Raw || !operand->getType().isMoveOnly()) && \"should not be copying move-only values in canonical SIL\"), function createCopyValue","signatureNext":"ConditionForwarding::run"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -package-name Pkg %s
protocol a {
  associatedtype b
}
public struct c {
  var d: Int
}
class e<f: a> {
  var g: f.b?
  init(g: f.b? = nil) {
    self.g = g
  }
}
class h<f: a>: e<f> {
}
protocol i<j> {
  associatedtype j
  func z() -> j
}
struct l<k, n, ac> {
  var ad: n
  var m: ac
}
extension l: i {
  func z() -> c {
    c(d: z().d)
  }
}
struct p: a {
  typealias b = c
}
func o(_ q: Int) -> i<c> {
  let s = q
  return l<p, _, _>(ad: s, m: s)
}
struct af: ~Copyable {
  var r: Int
}
enum ag: ~Copyable {
  case ah
  case ai(c)
  case aj(af)
}
func u(ak: consuming ag) -> c? {
  switch ak {
  case .ah:
    return nil
  case .ai(let g):
    return g
  case .aj(let al):
    return c(d: al.r)
  }
}
struct v: AsyncSequence {
  struct t: AsyncIteratorProtocol {
    var am: Int
    func next() -> c? {
      o(am).z()
    }
  }
  var an: Int
  func makeAsyncIterator() -> t {
    t(am: an)
  }
}
func x<y>(_: inout y, ao: Int) async {
  for await g in v(an: ao) {
    let ak: ag
    if g.d > 5 {
      ak = .aj(af(r: g.d))
    } else {
      ak = .ai(g)
    }
    h<p>()
  }
}
package func w(ao: Int) async -> c? {
  var ap = h<p>()
  await x(&ap, ao: ao)
  return ap.g
}
