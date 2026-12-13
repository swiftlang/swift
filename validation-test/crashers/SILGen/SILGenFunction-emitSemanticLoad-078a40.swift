// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitSemanticLoad(swift::SILLocation, swift::SILValue, swift::Lowering::TypeLowering const&, swift::Lowering::TypeLowering const&, swift::IsTake_t)","signatureAssert":"Assertion failed: (srcTL.getLoweredType().getAddressType() == src->getType()), function emitSemanticLoad","signatureNext":"Lowering::SILGenFunction::emitLoad"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a: Hashable {
}
struct b: a {
}
protocol c {
  associatedtype d: a
  associatedtype e
}
struct f: c {
  typealias d = b
  typealias e = Double
}
protocol g {
  associatedtype h
  var i: h {
    get
  }
}
struct j: g {
  var i: some c {
    f()
  }
}
struct k<l, m> {
  subscript(q: l) -> m? {
  }
}
struct n<o, l, m> where o == j.h, l == o.d, m == o.e {
  func p(q: l) -> KeyPath<k<j.h.d, j.h.e>, m?> {
    \.[q]
  }
}
