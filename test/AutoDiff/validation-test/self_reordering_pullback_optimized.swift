// RUN: %target-run-simple-swift(-O)
// REQUIRES: executable_test

import StdlibUnittest
import _Differentiation

protocol Protocol: Differentiable, FloatingPoint where TangentVector == Self {}
extension Double: Protocol {}
extension Float: Protocol {}

extension Protocol {
  func minus(_ other: Self) -> Self { self - other }

  @derivative(of: minus)
  func vjpMinus(_ other: Self) -> (value: Self, pullback: (Self) -> (Self, Self)) {
    valueWithPullback(at: self, other, of: -)
  }

  @inline(never)
  func check() {
    expectEqual((1, -1), gradient(at: self, Self(5)) { $0.minus($1) })
  }
}

var SelfReorderingPullbackTests = TestSuite("SelfReorderingPullback")
SelfReorderingPullbackTests.test("SelfReorderingPullback") {
  // Use array of `any Protocol` to avoid specializing
  // further `check()` calls against concrete types.
  let inputs : [any Protocol] = [Double(37), Float(42)]
  for input in inputs {
    input.check()
  }
}

runAllTests()
