// RUN: %target-run-simple-swift
// REQUIRES: executable_test

import StdlibUnittest
import _Differentiation

var SubsetParameterThunkTests = TestSuite("SubsetParameterThunks")

func inoutDirect(_ x: Float, _ y: inout Double, _ z: Float) {}

@derivative(of: inoutDirect)
func vjpInoutDirect(_ x: Float, _ y: inout Double, _ z: Float) -> (
  value: Void, pullback: (inout Double) -> (Float, Float)
) {
  return ((), { dy in
    dy = 3
    return (2, 4)
  })
}

SubsetParameterThunkTests.test("InoutParametersDirect") {
  @differentiable(reverse, wrt: x)
  @differentiable(reverse, wrt: y)
  @differentiable(reverse, wrt: z)
  func inoutDirectCaller(_ x: Float, _ y: Double, _ z: Float) -> Double {
    var result = y
    inoutDirect(x, &result, z)
    return result
  }

  let x: Float = 3
  let y: Double = 4
  let z: Float = 5
  expectEqual((2, 3, 4), gradient(at: x, y, z, of: inoutDirectCaller))
  expectEqual((3, 4), gradient(at: y, z, of: { y, z in inoutDirectCaller(x, y, z) }))
  expectEqual((2, 4), gradient(at: x, z, of: { x, z in inoutDirectCaller(x, y, z) }))
  expectEqual((2, 3), gradient(at: x, y, of: { x, y in inoutDirectCaller(x, y, z) }))
}

func inoutIndirect<T: Differentiable, U: Differentiable, V: Differentiable>(
  _ x: T, _ y: inout U, _ z: V
) {}

@derivative(of: inoutIndirect)
func vjpInoutIndirect<T: Differentiable, U: Differentiable, V: Differentiable>(
  _ x: T, _ y: inout U, _ z: V
) -> (
  value: Void, pullback: (inout U.TangentVector) -> (T.TangentVector, V.TangentVector)
) {
  return ((), { dy in
    return (.zero, .zero)
  })
}

SubsetParameterThunkTests.test("InoutParametersIndirect") {
  @differentiable(reverse, wrt: x)
  @differentiable(reverse, wrt: y)
  @differentiable(reverse, wrt: z)
  @differentiable(reverse)
  func inoutIndirectCaller<T: Differentiable, U: Differentiable, V: Differentiable>(
    _ x: T, _ y: U, _ z: V
  ) -> U {
    var result = y
    inoutIndirect(x, &result, z)
    return result
  }

  let x: Float = 3
  let y: Double = 4
  let z: Float = 5
  expectEqual((0, 1, 0), gradient(at: x, y, z, of: inoutIndirectCaller))
  expectEqual((1, 0), gradient(at: y, z, of: { y, z in inoutIndirectCaller(x, y, z) }))
  expectEqual((0, 0), gradient(at: x, z, of: { x, z in inoutIndirectCaller(x, y, z) }))
  expectEqual((0, 1), gradient(at: x, y, of: { x, y in inoutIndirectCaller(x, y, z) }))
}

SubsetParameterThunkTests.test("ThunkResults") {
  @differentiable(reverse)
  func pair(_ x: Float) -> (Float, Double) {
    (2 * x, 3 * Double(x))
  }

  @differentiable(reverse)
  func pairT<T: Differentiable>(_ x: T) -> (T, T) {
    (x, x)
  }

  func first(_ x: Float) -> Float { pair(x).0 }
  func second(_ x: Float) -> Double { pair(x).1 }

  expectEqual(2.0, gradient(at: Float(4), of: first))
  expectEqual(3.0, gradient(at: Float(4), of: second))
}

SubsetParameterThunkTests.test("ThunkParameters") {
  @differentiable(reverse, wrt: x)
  func plain<T: Differentiable>(
    _ x: T, _ fixed: T, _ f: @differentiable(reverse) (T, T) -> T
  ) -> T {
    f(x, fixed)
  }

  @differentiable(reverse, wrt: x)
  func alsoEquatable<T: Differentiable & Equatable>(
    _ x: T, _ fixed: T, _ f: @differentiable(reverse) (T, T) -> T
  ) -> T {
    f(x, fixed)
  }

  @differentiable(reverse)
  func multiply(_ x: Float, _ y: Float) -> Float { x * y }

  expectEqual(2.0, gradient(at: Float(3)) { x in plain(x, 2, multiply) })
  expectEqual(2.0, gradient(at: Float(3)) { x in alsoEquatable(x, 2, multiply) })
}

SubsetParameterThunkTests.test("ThunkBoth") {
  @differentiable(reverse)
  func pairT<T: Differentiable, U: Differentiable>(_ x: T, _ y: U) -> (U, T) {
    (y, x)
  }

  @differentiable(reverse)
  func firstT<T: Differentiable>(_ x: T) -> T {
    return pairT(42, x).0
  }

  @differentiable(reverse)
  func secondT<T: Differentiable>(_ x: T) -> Double {
    return pairT(42, x).1
  }

  expectEqual(1.0, gradient(at: Float(4), of: firstT))
  expectEqual(0.0, gradient(at: Float(4), of: secondT))
}

SubsetParameterThunkTests.test("ThunkBothValue") {
  @differentiable(reverse, wrt: x)
  func plain<T: Differentiable, U: Differentiable>(
    _ x: T, _ fixed: U, _ f: @differentiable(reverse) (T, U) -> (T, U)
  ) -> U {
    f(x, fixed).1
  }

  @differentiable(reverse, wrt: x)
  func alsoEquatable<T: Differentiable & Equatable, U: Differentiable & Equatable>(
    _ x: T, _ fixed: U, _ f: @differentiable(reverse) (U, T) -> (U, T)
  ) -> U {
    f(fixed, x).0
  }

  @differentiable(reverse)
  func multiplyAdd(_ x: Float, _ y: Double) -> (Float, Double) { (x * Float(y), Double(x) + y) }

  expectEqual(1.0, gradient(at: Float(3)) { x in plain(x, 2.0, multiplyAdd) })
  expectEqual(2.0, gradient(at: Double(3)) { x in alsoEquatable(x, 2.0, multiplyAdd) })
}

runAllTests()
