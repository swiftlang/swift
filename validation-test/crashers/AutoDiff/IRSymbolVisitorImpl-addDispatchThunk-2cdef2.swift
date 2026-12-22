// {"extraArgs":["-enable-library-evolution"],"kind":"emit-irgen","original":"96621aeb","signature":"IRSymbolVisitorImpl::addDispatchThunk(swift::SILDeclRef)","signatureNext":"SILSymbolVisitorImpl::visitClassDecl::VTableVisitor::addMethod"}
// RUN: not --crash %target-swift-frontend -emit-irgen -enable-library-evolution %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
class a {
}
protocol b {
  typealias c = (UnsafeMutableRawPointer, Int) -> Int32
}
func d(e: Double) -> Double {
  1.5
}
public class f {
  var g: Int
  init(g: Int) {
    self.g = g
  }
  func h<i>(
    _ e: i,
    _: (i) -> i
  ) -> i {
    e
  }
}
public class j<i>: f, b {
  var k: i
  var v: a
  static var l: c {
    { _, m in
      Int32()
    }
  }
  init(g: Int, k: i, n: Bool, o: Bool) {
    self.k = k
    v = a()
    super.init(g: g)
  }
  func p<t>(
    _ w: t,
    _ x: @escaping (i) -> i
  ) -> ((i) -> i, t) {
    (x, w)
  }
}
public class u: j<Double> {
  var q: a
  init(g: Int) {
    q = a()
    do {
      super.init(g: g, k: Double(), n: false, o: g == 9)
    }
  }
  @differentiable()
  func r(e: Double) async -> Double {
    k
  }
  func s(e: Double) -> Double {
    let (y, _) = p(Self.l, d)
    return h(e, y)
  }
}
