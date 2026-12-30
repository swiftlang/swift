// {"kind":"emit-irgen","original":"a86380ec","signature":"swift::irgen::CallEmission::emitToExplosion(swift::irgen::Explosion&, bool)","signatureAssert":"Assertion failed: (LastArgWritten == 0 && \"@guaranteed_address/@inout along with indirect result?\"), function emitToExplosion","signatureNext":"IRGenSILFunction::visitFullApplySite"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null %s
// REQUIRES: OS=macosx
import _Differentiation
struct a {
  var Double = 0.0
  var b = 0.0
  var c = 0.0
  var d = 0.0
  var e = 0.0
}
protocol f {
  var g: a {
    borrow
  }
}
struct h: f {
  var i: a
  init(_ g: a) {
    i = g
  }
  var g: a {
    borrow {
      i
    }
  }
}
class j {
}
func k(_: j) -> Double {
  1.0
}
struct l<m>: Differentiable {
  var n: m
  var o: Double
}
struct u: Differentiable {
  var v: [a]
  static func w(_: a, q: Double) -> l<a> {
    let r = a()
    return l(n: r, o: r.e)
  }
  func x(y: j) -> l<a> {
    let s = k(y)
    let z = a()
    return u.w(z, q: s)
  }
}
func t(aa: a, y: j) -> (Double, u.TangentVector) {
  var ab: f = h(aa)
  let ac = u(v: [ab.g])
  return valueWithGradient(at: ac) { p in
    p.x(y: y).o
  }
}
