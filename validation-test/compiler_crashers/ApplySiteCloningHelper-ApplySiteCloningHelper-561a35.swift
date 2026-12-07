// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::TypeSubstCloner<swift::GenericCloner>::ApplySiteCloningHelper::ApplySiteCloningHelper(swift::ApplySite, swift::TypeSubstCloner<swift::GenericCloner>&)","signatureAssert":"Assertion failed: (Subs.empty() || SubstCalleeSILType == Callee->getType().substGenericArgs( AI.getModule(), Subs, Builder.getTypeExpansionContext())), function ApplySiteCloningHelper","signatureNext":"TypeSubstCloner::visitTryApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
protocol a {
  associatedtype b: Error
  associatedtype c
}
protocol d {
}
protocol e: a, d {
  typealias f = c
  func g(_: f) throws(b) -> Int
}
protocol h: e {
}
extension d {
  var i: Int {
    _read {
      yield 2
    }
  }
}
struct j {
  var k: Int
  init(_ k: Int) {
    self.k = k
  }
  func u<l: e>(
    _ m: inout l,
    v: Bool
  ) throws(l.b) -> Int where l.f == () throws(l.b) -> Int {
    let w: Int
    switch v {
    case true:
      w = 1
    case false:
      w = 2
    }
    return try m.g {
      w
    }
  }
}
class n: h {
  typealias b = Never
  typealias c = () -> Int
  var o = 1
  func g(_ x: () -> Int) -> Int {
    x()
  }
}
enum p: Error {
}
@available(SwiftStdlib 6.0, *)
class q: h {
  typealias b = p
  typealias c = () throws(p) -> Int
  func g(_: () throws(p) -> Int) -> Int {
    i
  }
}
struct t {
  var r = 0
}
public func s(y: Bool) -> Int {
  var z = t()
  var aa = n()
  j(z.r)
    .u(&aa, v: y)
  return aa.o
}
