// RUN: %target-run-simple-swift
// REQUIRES: executable_test

import StdlibUnittest
import _Differentiation

var tests = TestSuite("PullbackAdjointBufferSwap")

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

@differentiable(reverse)
func exchange(_ left: inout [Float], _ right: inout [Float], if condition: Bool) {
  if condition { (left, right) = (right, left) }
}

tests.test("InoutAdjointsAcrossBranch") {
  for shouldExchange in [true, false] {
    let (dx, dy) = gradient(at: [Float(2)], [Float(5)]) { x, y in
      var left = x
      var right = y
      exchange(&left, &right, if: shouldExchange)
      return left[0] + 2 * right[0]
    }
    expectEqual(shouldExchange ? [2] : [1], dx)
    expectEqual(shouldExchange ? [1] : [2], dy)
  }
}

@differentiable(reverse)
func sumLoop(_ rows: [[Float]]) -> Float {
  var sum: Float = 0
  var i = 0
  while i < rows.count {
    let row = rows[i]
    i += 1
    if row.isEmpty { continue }
    sum += row[0]
  }
  return sum
}

tests.test("LoopLocalAdjointsAcrossBackedges") {
  let rows: [[Float]] = [[], [], [], [2]]
  expectEqual([[], [], [], [1]], gradient(at: rows, of: sumLoop))
}

@differentiable(reverse)
func padded(_ input: [Float]) -> [Float] {
  var result = input
  for _ in 0..<2 {
    result.append(0)
  }
  return result
}

tests.test("Padded") {
  let (value, pullback) = valueWithPullback(at: [2, 3], of: padded)
  expectEqual([2, 3, 0, 0], value)
  expectEqual([1, 2], pullback([1, 2, 3, 4]))
}

runAllTests()
