// RUN: %target-run-simple-swift
// REQUIRES: executable_test

import StdlibUnittest
import _Differentiation

var tests = TestSuite("PullbackAdjointBufferLoops")

@differentiable(reverse)
func identity<T: Differentiable>(_ x: T) -> T { x }

@differentiable(reverse, wrt: x)
func sumLoop<T: Differentiable>(
  _ x: T, next: () -> Bool?,
  project: @differentiable(reverse) (T) -> Float
) -> Float {
  var result: Float = 0
  while let add = next() {
    let y = identity(x)
    if add {
      result += project(y)
      continue
    }
    result -= project(y)
  }
  return result
}

tests.test("LoopLocalAdjointsAcrossBackedges") {
  var steps = [true, true, false, true, false].makeIterator()
  expectEqual(1, gradient(at: Float(1)) { x in
    sumLoop(x, next: { steps.next() }, project: { $0 })
  })
}

final class Accumulation {}

struct Scalar: AdditiveArithmetic, Differentiable {
  typealias TangentVector = Self
  var value: Float
  @noDerivative var accumulation: Accumulation?

  static let zero = Self(value: 0)
  static func == (lhs: Self, rhs: Self) -> Bool { lhs.value == rhs.value }
  static func + (lhs: Self, rhs: Self) -> Self { Self(value: lhs.value + rhs.value) }
  static func - (lhs: Self, rhs: Self) -> Self { Self(value: lhs.value - rhs.value) }
  static func += (lhs: inout Self, rhs: Self) {
    if lhs.accumulation == nil {
      lhs.accumulation = Accumulation()
    } else {
      expectTrue(isKnownUniquelyReferenced(&lhs.accumulation))
    }
    lhs.value += rhs.value
  }
}

extension Array where Element: Differentiable {
  @differentiable(reverse, wrt: self)
  mutating func firstValue(_ element: @differentiable(reverse) (Element) -> Float) -> Float {
    element(self[0])
  }
}

@differentiable(reverse, wrt: (left, right))
func weightedSum<T: Differentiable>(
  _ left: [T], _ right: [T], next: () -> Bool,
  element: @differentiable(reverse) (T) -> Float
) -> Float {
  var x = left
  var y = right
  var result: Float = 0
  while next() {
    result += x.firstValue(element)
    result -= y.firstValue(element)
  }
  result += x.firstValue(element)
  return result
}

tests.test("ArrayAdjointStorageAcrossLoop") {
  let input: [Scalar] = [.zero]
  var steps = (0..<3).makeIterator()
  let (dx, dy) = gradient(at: input, input) { x, y in
    weightedSum(x, y, next: { steps.next() != nil }, element: { $0.value })
  }
  expectEqual([4], dx.base.map(\.value))
  expectEqual([-3], dy.base.map(\.value))
}

runAllTests()
