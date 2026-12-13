// {"extraArgs":["-enable-library-evolution"],"kind":"emit-sil","original":"39850eb0","signature":"swift::autodiff::PullbackCloner::Implementation::run()","signatureAssert":"Assertion failed: (srcAddr->getType() == destAddr->getType()), function createCopyAddr","signatureNext":"PullbackCloner::run"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-library-evolution %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
protocol a {
  associatedtype b: Differentiable
}
public struct c: Differentiable {
}
struct d: a {
  typealias b = c
}
protocol e {
  associatedtype b
  var f: b {
    get
  }
}
struct g: e {
  var f: some a {
    d()
  }
}
struct h<b, i> where b == g.b, i == b.b {
  @differentiable()
  func j(k: i) -> i {
    k
  }
}
