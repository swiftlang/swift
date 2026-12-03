// RUN: %target-run-simple-swift(-Xfrontend -enable-verify-exclusivity)
// REQUIRES: executable_test

import StdlibUnittest
import _Differentiation

@differentiable(reverse)
func projected(_ x: [Float], _ y: [Float], _ first: Bool) -> [Float] {
  var pair = (x, y)
  if first { pair.1 = pair.0 }
  return pair.1
}

var tests = TestSuite("PullbackAdjointBufferProjection")
tests.test("TupleFieldAcrossBranch") {
  let x: [Float] = [2]
  let y: [Float] = [5]
  let seed = [Float].TangentVector([11])
  for first in [true, false] {
    let (value, pullback) = valueWithPullback(at: x, y) { projected($0, $1, first) }
    let (dx, dy) = pullback(seed)
    expectEqual(first ? x : y, value)
    expectEqual(first ? seed : .zero, dx)
    expectEqual(first ? .zero : seed, dy)
  }
}
runAllTests()
