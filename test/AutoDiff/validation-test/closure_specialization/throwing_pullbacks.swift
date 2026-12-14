// RUN: %target-run-simple-swift(-O)
// REQUIRES: executable_test

import _Differentiation

struct Rejected: Error {}

@differentiable(reverse, wrt: x)
func square(_ x: Float, _ reject: Bool) throws -> Float {
  if reject { throw Rejected() }
  return x * x
}

@derivative(of: square, wrt: x)
func vjpSquare(_ x: Float, _ reject: Bool) throws -> (value: Float, pullback: (Float) -> Float) {
  if reject { throw Rejected() }
  return (x * x, { 2 * x * $0 })
}

// square always returns in foldedError and always throws in foldedSuccess.
// In both functions, the BTE also records the pullback for x * x.
@differentiable(reverse)
public func foldedError(_ x: Float) -> Float {
  do { return try square(x * x, false) }
  catch { return x }
}

@differentiable(reverse)
public func foldedSuccess(_ x: Float) -> Float {
  do { return try square(x * x, true) }
  catch { return x }
}

// The pullback reads the payload of its single BTE case at entry.
@differentiable(reverse, wrt: x)
public func propagate(_ x: Float, _ reject: Bool) throws -> Float {
  try square(x, reject)
}

for x: Float in [-2, 2] {
  precondition(valueWithGradient(at: x, of: foldedError) == (16, 16 * x))
  precondition(valueWithGradient(at: x, of: foldedSuccess) == (x, 1))
  for reject in [false, true] {
    do {
      let result = try valueWithGradient(at: x) { try propagate($0, reject) }
      precondition(!reject && result == (x * x, 2 * x))
    } catch is Rejected {
      precondition(reject)
    }
  }
}
