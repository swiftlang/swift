// RUN: %target-run-simple-swift
// REQUIRES: executable_test

import StdlibUnittest
import _Differentiation

@differentiable(reverse)
func applyOrReset<T: AdditiveArithmetic & Differentiable>(
  _ state: inout T, _ input: Float,
  _ transform: @differentiable(reverse) (Float) throws -> Float
) -> Float {
  do {
    return try transform(input)
  } catch _ {
    state = .zero
    return input
  }
}

enum Stop: Error { case negative }

@differentiable(reverse)
func triple(_ x: Float) throws -> Float {
  if x < 0 { throw Stop.negative }
  return 3 * x
}

var tests = TestSuite("PullbackAdjointBufferEdges")
tests.test("ThrowingInout") {
  for y in [Float(-2), 2] {
    let (dx, dy) = gradient(at: Float(1), y) { x, y in
      var state = x
      let value = applyOrReset(&state, y, triple)
      return state + 2 * value
    }
    expectEqual(y < 0 ? 0 : 1, dx)
    expectEqual(y < 0 ? 2 : 6, dy)
  }
}
runAllTests()
