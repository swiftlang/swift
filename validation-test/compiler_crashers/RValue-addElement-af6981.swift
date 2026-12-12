// {"kind":"emit-silgen","original":"786aa9d7","signature":"swift::Lowering::RValue::addElement(swift::Lowering::RValue&&) &","signatureAssert":"Assertion failed: (elementsToBeAdded >= element.values.size() && \"rvalue too full\"), function addElement","signatureNext":"RValueEmitter::visitTupleExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
  associatedtype b
  func v() -> b
}
struct c<d>: a {
  init(_: d) {
  }
  func v() -> d {
  }
}
extension a {
  func e<m>(
    w: (b) -> m
  ) -> some a {
    c(w(v()))
  }
  func f<u>(
    x: (Self) -> u
  ) {
  }
}
struct g<h, i> {
  var j: h
  init(_: h, k: i) {
  }
  func l() -> some a {
    c(j)
  }
}
func n() {
}
func o<p>(
  y: p
) {
  let q = {
  }
  let z = g(y, k: y)
  let r = z.l()
  let aa = r.e { s in
    (s, q)
  }
  let t = n
  aa.f { ab in
    (ab.v(), t)
  }
}
