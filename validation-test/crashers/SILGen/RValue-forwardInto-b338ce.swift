// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","original":"3562597d","signature":"swift::Lowering::RValue::forwardInto(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::Initialization*) &&","signatureAssert":"Assertion failed: (isPlusOneOrTrivial(SGF) && \"Can not forward borrowed RValues\"), function forwardInto","signatureNext":"Lowering::SILGenFunction::emitCopyLValueInto"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-sil-opaque-values %s
protocol a {
}
protocol b {
  associatedtype c
  associatedtype d
  func e(f: c) -> d
}
struct g<h>: a {
  let i: h
}
struct j<k: a>: b {
  func e(f s: k) -> some a {
    s
  }
}
class l<r: b> {
  init(t: r, u: r.c) {
  }
}
func m<r, h>(
  v: r.Type,
  n: h
) -> ReferenceWritableKeyPath<l<r>, r.d> {
}
func o<h>(
  n: h,
  p: g<h>
) {
  let t = j<g<h>>()
  let q = l(t: t, u: p)
  let w = m(v: j<g<h>>.self, n: n)
  let x = q[keyPath: w]
}
