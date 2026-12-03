// REQUIRES: executable_test
// RUN: %target-run-simple-swift(-Xfrontend -sil-verify-all)
// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all)
// RUN: %target-swift-frontend -emit-sil -O -sil-verify-all -module-name src %s | %FileCheck %s

import _Differentiation
import StdlibUnittest

var tests = TestSuite("UnusedBranchTracingEnum")

// CHECK-LABEL:  enum _AD__$s3src13tupleRecoveryySf_SftSf_SfSbtF_bb5__Pred__src_0_1_wrt_0_1_spec_bb1_1_b8be582b41f1f76ee0dff9e91eb6d86b {
// CHECK-NEXT:     case bb1((predecessor: _AD__$s3src13tupleRecoveryySf_SftSf_SfSbtF_bb1__Pred__src_0_1_wrt_0_1, (_: Float)?))

// CHECK-LABEL:     enum _AD__$s3src11recoverPairySf_SftSf_SfS2btF_bb5__Pred__src_0_1_wrt_0_1_spec_bb3_1_dc83b4727e50d9419b5c5e5e9c8abcb1 {
// CHECK-NEXT:        case bb3((predecessor: _AD__$s3src11recoverPairySf_SftSf_SfS2btF_bb3__Pred__src_0_1_wrt_0_1_spec_bb0_0_0a5fe3c3db243ddef89d52174fd19c5f, (_: Float)?))
// CHECK-LABEL:     enum _AD__$s3src11recoverPairySf_SftSf_SfS2btF_bb4__Pred__src_0_1_wrt_0_1_spec_bb3_1_e2b1d7ad6742891815ad904b22928079 {
// CHECK-NEXT:        case bb3((predecessor: _AD__$s3src11recoverPairySf_SftSf_SfS2btF_bb3__Pred__src_0_1_wrt_0_1_spec_bb0_0_0a5fe3c3db243ddef89d52174fd19c5f, (_: Float)?))

// MARK: - Optional callback payloads

public enum Negative: Error {
  case input
}

@differentiable(reverse)
public func positiveSquare(_ x: Float) throws -> Float {
  if x < 0 { throw Negative.input }
  return x * x
}

@derivative(of: positiveSquare)
public func positiveSquareVJP(_ x: Float) throws -> (value: Float, pullback: (Float) -> Float) {
  if x < 0 { throw Negative.input }
  return (x * x, { 2 * x * $0 })
}

// CHECK:        // specialized pullback of recoveringSquare(_:_:)
// CHECK-LABEL:  {{^}}sil private @$s3src16recoveringSquareyS2f_SbtFTJpSUpSr00171_41$s3src16recoveringSquareyS2f_SbtFTJrSUpSr$s3src050_AD__$s3src16recoveringSquareyS2f_SbtF_bb4__Pred__A52_0_wrt_0_spec_bb3_1_f62a892cb7bfdce00781af05a4a3a6dfOD_BgHCDezofueTf1nb_n :
// CHECK:        bb[[#]](%[[#]] : $Float, %[[#SAVED:]] : $Optional<(_: Float)>):
// CHECK-NEXT:     switch_enum %[[#SAVED]], case #Optional.some!enumelt: bb[[#SOME:]], case #Optional.none!enumelt:
// CHECK:        bb[[#SOME]](%[[#CAPTURES:]] : $(_: Float)):
// CHECK-NEXT:     %[[#]] = tuple_extract %[[#CAPTURES]], 0

@differentiable(reverse, wrt: x)
public func recoveringSquare(_ x: Float, _ flag: Bool) -> Float {
  if flag {
    do { return try positiveSquare(x) }
    catch { return x }
  }
  return x * x
}

// Selecting the constant second result leaves a pullback whose only use of
// the branch tracing enum is to destroy it.
@differentiable(reverse, wrt: (x, y))
public func tupleRecovery(_ x: Float, _ y: Float, _ flag: Bool) -> (Float, Float) {
  if flag {
    do { return (try positiveSquare(y), 1) }
    catch { return (x, 1) }
  }
  return (y * y, 6)
}

@differentiable(reverse, wrt: (x, y))
public func recoverySecond(_ x: Float, _ y: Float, _ flag: Bool) -> Float {
  tupleRecovery(x, y, flag).1
}

tests.test("NormalAndError") {
  let normal = valueWithPullback(at: Float(3), of: { recoveringSquare($0, true) })
  expectEqual(9, normal.value)
  expectEqual(12, normal.pullback(2))

  let error = valueWithPullback(at: Float(-3), of: { recoveringSquare($0, true) })
  expectEqual(-3, error.value)
  expectEqual(2, error.pullback(2))

  let fallback = valueWithPullback(at: Float(-3), of: { recoveringSquare($0, false) })
  expectEqual(9, fallback.value)
  expectEqual(-12, fallback.pullback(2))
}
tests.test("OptionalCaptureWithUnusedBranchTracingEnum") {
  for (y, flag, first, second): (Float, Bool, Float, Float) in [
    (2, true, 4, 1), (-2, true, 3, 1), (2, false, 4, 6)
  ] {
    let pair = tupleRecovery(3, y, flag)
    expectEqual((first, second), pair)
    let result = valueWithPullback(at: Float(3), y, of: {
      recoverySecond($0, $1, flag)
    })
    expectEqual(second, result.value)
    expectEqual((0, 0), result.pullback(1))
    expectEqual((0, 0), result.pullback(2))
  }
}

// MARK: - Duplicated Optional.none payloads

public enum Failure: Error { case first, second }

@differentiable(reverse, wrt: x)
public func square(_ x: Float, _ flag: Bool) throws -> Float {
  if x < 0 { throw Failure.first }
  if flag { throw Failure.second }
  return x * x
}

@derivative(of: square, wrt: x)
public func squareVJP(_ x: Float, _ flag: Bool) throws
  -> (value: Float, pullback: (Float) -> Float) {
  if x < 0 { throw Failure.first }
  if flag { throw Failure.second }
  return (x * x, squarePullback(x))
}

// Delay exposing the callback until jump threading duplicates the error edge.
@_semantics("inline_late")
func squarePullback(_ x: Float) -> (Float) -> Float { { 2 * x * $0 } }

// Jump threading duplicates the second error path. CSE reuses the first
// path's dominating Optional.none, so the duplicate constructors save the
// same SSA values.
@differentiable(reverse, wrt: (x, y))
public func recover(_ x: Float, _ y: Float, _ a: Bool, _ b: Bool) -> Float {
  do { return try square(y, a) }
  catch {
    do { return try square(x, b) }
    catch { return x < 0 ? y : x }
  }
}

// The pullback for the constant component only destroys its branch tracing enum.
// CHECK:           // reverse-mode derivative of recoverPair(_:_:_:_:)
// CHECK-LABEL:     {{^}}sil @$s3src11recoverPairySf_SftSf_SfS2btFTJrSSUUpSSr :
// CHECK:             // function_ref specialized pullback of recoverPair(_:_:_:_:)
// CHECK-NEXT:        %[[#PULLBACK:]] = function_ref @$s3src11recoverPairySf_SftSf_SfS2btFTJpSSUUpSSr00179_47$s3src11recoverPairySf_SftSf_SfS2btFTJrSSUUpSSr$s3src031_AD__$s3src11recoverPairySf_Sfte1_e17S2btF_bb2__Pred__A50_0_1_wrt_0_1_spec_490542e4e6314f7787f3f5c9fdf751eeOD_EDHIGeoxfCeTf1nnb_nTf4nnd_n : $@convention(thin) (Float, Float) -> (Float, Float)
// CHECK-NEXT:        %[[#CLOSURE:]] = thin_to_thick_function %[[#PULLBACK]]
// CHECK-NEXT:        %[[#RESULT:]] = tuple (%[[#]], %[[#]], %[[#CLOSURE]])
// CHECK-NEXT:        return %[[#RESULT]]

@differentiable(reverse, wrt: (x, y))
public func recoverPair(_ x: Float, _ y: Float, _ a: Bool, _ b: Bool) -> (Float, Float) {
  do { return (try square(y, a), 1) }
  catch {
    do { return (try square(x, b), 2) }
    catch { return (x < 0 ? y : x, 3) }
  }
}

@differentiable(reverse, wrt: (x, y))
public func recoveryTag(_ x: Float, _ y: Float, _ a: Bool, _ b: Bool) -> Float {
  recoverPair(x, y, a, b).1
}

tests.test("DuplicatedOptionalNone") {
  for a in [false, true] {
    for b in [false, true] {
      for x: Float in [-2, 0, 2] {
        for y: Float in [-2, 0, 2] {
          let result = valueWithPullback(at: x, y, of: { recover($0, $1, a, b) })
          let expectedValue: Float
          let dx: Float
          let dy: Float
          if y >= 0 && !a {
            expectedValue = y * y
            dx = 0
            dy = 2 * y
          } else if x >= 0 && !b {
            expectedValue = x * x
            dx = 2 * x
            dy = 0
          } else if x < 0 {
            expectedValue = y
            dx = 0
            dy = 1
          } else {
            expectedValue = x
            dx = 1
            dy = 0
          }
          precondition(result.value == expectedValue)
          let tag = valueWithPullback(at: x, y, of: { recoveryTag($0, $1, a, b) })
          precondition(tag.value == (y >= 0 && !a ? 1 : x >= 0 && !b ? 2 : 3))
          precondition(tag.pullback(1) == (0, 0))
          for seed: Float in [0, 1, -2, 1] {
            let gradient = result.pullback(seed)
            precondition(gradient.0 == dx * seed && gradient.1 == dy * seed)
          }
        }
      }
    }
  }
}

// MARK: - Trivial branch tracing enum elimination

// CHECK:           // reverse-mode derivative of tupleBranch(_:_:)
// CHECK-LABEL:     {{^}}sil @$s3src11tupleBranchySf_SftSf_SftFTJrSSpSSr :
// CHECK:             // function_ref specialized pullback of tupleBranch(_:_:)
// CHECK-NEXT:        %[[#PULLBACK:]] = function_ref @$s3src11tupleBranchySf_SftSf_SftFTJpSSpSSr00188_42$s3src11tupleBranchySf_SftSf_SftFTJrSSpSSr$s3src031_AD__$s3src11tupleBranchySf_Sfte1_f13F_bb7__Pred__A68_0_1_wrt_0_1_spec_bb5_1_2_3_bb2_1_2_906385a2f07bc77ab22f1a38e371b56aOD_DuDJAfgHfcfTf1nnb_nTf4nnd_n : $@convention(thin) (Float, Float) -> (Float, Float)
// CHECK-NEXT:        %[[#CLOSURE:]] = thin_to_thick_function %[[#PULLBACK]]
// CHECK-NEXT:        %[[#RESULT:]] = tuple (%[[#]], %[[#]], %[[#CLOSURE]])
// CHECK-NEXT:        return %[[#RESULT]]

// CHECK:        // specialized pullback of tupleRecovery(_:_:_:)
// CHECK-LABEL:  {{^}}sil private [signature_optimized_thunk] [heuristic_always_inline] @$s3src13tupleRecoveryySf_SftSf_SfSbtFTJpSSUpSSr00186_47$s3src13tupleRecoveryySf_SftSf_SfSbtFTJrSSUpSSr$s3src033_AD__$s3src13tupleRecoveryySf_Sfte1_e16SbtF_bb4__Pred__A56_0_1_wrt_0_1_spec_bb3_1_a686c5c88856101d6b8c74a3af4a6defOD_cpDAAfJEfJeTf1nnb_nTf4nnd_n : $@convention(thin) (Float, Float) -> (Float, Float) {
// CHECK-NOT:      release_value
// CHECK:        } // end sil function

// CHECK:           // specialized pullback of tupleBranch(_:_:)
// CHECK-LABEL:     {{^}}sil private [signature_optimized_thunk] [heuristic_always_inline] @$s3src11tupleBranchySf_SftSf_SftFTJpSSpSSr00188_42$s3src11tupleBranchySf_SftSf_SftFTJrSSpSSr$s3src031_AD__$s3src11tupleBranchySf_Sfte1_f13F_bb7__Pred__A68_0_1_wrt_0_1_spec_bb5_1_2_3_bb2_1_2_906385a2f07bc77ab22f1a38e371b56aOD_DuDJAfgHfcfTf1nnb_nTf4nnd_n : $@convention(thin) (Float, Float) -> (Float, Float) {
// CHECK-NOT:         release_value
// CHECK:           } // end sil function

// This tuple-result pullback only destroys its branch tracing enum. Replacing
// the stored closures with Float captures makes the enum trivial.
@differentiable(reverse)
public func tupleBranch(_ x: Float, _ y: Float) -> (Float, Float) {
  if x < 0 {
    if y > 0 { return (3 * y * y, 1) }
    return (0, 1)
  }
  if y > 0 { return (4 * y * y * y, 6) }
  return (0, 6)
}

@differentiable(reverse)
public func secondComponent(_ x: Float, _ y: Float) -> Float {
  tupleBranch(x, y).1
}

tests.test("TrivialBranchTracingEnum") {
  for (x, y, first, second): (Float, Float, Float, Float) in [
    (-1, 2, 12, 1), (-1, 0, 0, 1), (1, 2, 32, 6), (1, 0, 0, 6)
  ] {
    let result = tupleBranch(x, y)
    precondition(result.0 == first)
    precondition(result.1 == second)
    let (value, pullback) = valueWithPullback(at: x, y, of: secondComponent)
    let (dx, dy) = pullback(1)
    precondition(value == second)
    precondition(dx == 0 && dy == 0)
  }
}

runAllTests()
