// REQUIRES: executable_test
// RUN: %target-run-simple-swift(-O)

// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -emit-sil %s -O -module-name=src > %t/out.sil
// RUN: cat %t/out.sil | %FileCheck %s --check-prefix=CHECK1
// RUN: cat %t/out.sil | %FileCheck %s --check-prefix=CHECK2
// RUN: cat %t/out.sil | %FileCheck %s --check-prefix=CHECK3
// RUN: cat %t/out.sil | %FileCheck %s --check-prefix=CHECK4
// RUN: cat %t/out.sil | %FileCheck %s --check-prefix=CHECK5
// RUN: cat %t/out.sil | %FileCheck %s --check-prefix=CHECK6
// RUN: cat %t/out.sil | %FileCheck %s --check-prefix=CHECK7
// RUN: cat %t/out.sil | %FileCheck %s --check-prefix=CHECK7DISTINCT
// RUN: cat %t/out.sil | %FileCheck %s --check-prefix=CHECK8
// RUN: cat %t/out.sil | %FileCheck %s --check-prefix=CHECK9

import _Differentiation
import StdlibUnittest

@inline(never)
@differentiable(reverse)
func square(_ x: Double) -> Double {
  x * x
}

public protocol Test1Protocol {
  func value() -> Double
}

// CHECK1: // test1Entry(_:)
// CHECK1: sil [signature_optimized_thunk] [heuristic_always_inline] @$s3src10test1EntryySdAA13Test1Protocol_pF : $@convention(thin) (@in_guaranteed any Test1Protocol) -> Double {
// CHECK1-NOT: differentiable_function
// CHECK1: } // end sil function '$s3src10test1EntryySdAA13Test1Protocol_pF'

// CHECK1: // specialized test1Entry(_:)
// CHECK1: sil shared @$s3src10test1EntryySdAA13Test1Protocol_pFTf4e_n : $@convention(thin) <τ_0_0 where τ_0_0 : Test1Protocol> (@in_guaranteed τ_0_0) -> Double {
// CHECK1-NOT: differentiable_function
// CHECK1: } // end sil function '$s3src10test1EntryySdAA13Test1Protocol_pFTf4e_n'

// CHECK1: // specialized test1WithSquare(_:)
// CHECK1: sil shared [noinline] @$s3src15test1WithSquareyS4dYjrXEXEF64$s3src10test1EntryySdAA13Test1Protocol_pF0B8EvaluateL_yS3dYjrXEFAA0iJ0_pTf1c_nTf4e_n : $@convention(thin) <τ_0_0 where τ_0_0 : Test1Protocol> (@in_guaranteed τ_0_0) -> Double {
// CHECK1-NOT: differentiable_function
// CHECK1: } // end sil function '$s3src15test1WithSquareyS4dYjrXEXEF64$s3src10test1EntryySdAA13Test1Protocol_pF0B8EvaluateL_yS3dYjrXEFAA0iJ0_pTf1c_nTf4e_n'

// CHECK1: // specialized test1Evaluate #1 (_:) in test1Entry(_:)
// CHECK1: sil private [noinline] @$s3src10test1EntryySdAA13Test1Protocol_pF0B8EvaluateL_yS3dYjrXEF18$s3src6squareyS2dFS2dIgyd_0gH8FTJfSpSrS4dIegyd_Igydo_0gh4FTJrjK0S4dIegyd_Igydo_Tf1an_nTf4e_n : $@convention(thin) <τ_0_0 where τ_0_0 : Test1Protocol> (@in_guaranteed τ_0_0) -> Double {
// CHECK1-NOT: differentiable_function
// CHECK1: } // end sil function '$s3src10test1EntryySdAA13Test1Protocol_pF0B8EvaluateL_yS3dYjrXEF18$s3src6squareyS2dFS2dIgyd_0gH8FTJfSpSrS4dIegyd_Igydo_0gh4FTJrjK0S4dIegyd_Igydo_Tf1an_nTf4e_n'

@inline(never)
func test1WithSquare(
  _ body: (@differentiable(reverse) (Double) -> Double) -> Double
) -> Double {
  body(square)
}

public func test1Entry(_ p: any Test1Protocol) -> Double {
  @inline(never)
  func test1Evaluate(
    _ function: @differentiable(reverse) (Double) -> Double
  ) -> Double {
    gradient(at: p.value(), of: function)
  }

  return test1WithSquare(test1Evaluate)
}

public class Test2Base {
  public let value: Double

  public init(_ value: Double) {
    self.value = value
  }
}

public class Test2Derived: Test2Base {}

@inline(never)
@differentiable(reverse, wrt: x)
func test2Evaluate(_ x: Double, _ context: Test2Base) -> Double {
  x * x + context.value
}

@inline(never)
func test2UseConverted(
  _ x: Double,
  _ context: Test2Derived,
  _ function: @differentiable(reverse)
    (Double, @noDerivative Test2Derived) -> Double
) -> Double {
  function(x, context)
}

// CHECK2: // test2Entry(_:_:)
// CHECK2: sil @$s3src10test2EntryyS2d_AA12Test2DerivedCtF : $@convention(thin) (Double, @guaranteed Test2Derived) -> Double {
// CHECK2-NOT: differentiable_function
// CHECK2: } // end sil function '$s3src10test2EntryyS2d_AA12Test2DerivedCtF'

// CHECK2: // test2Evaluate(_:_:)
// CHECK2: sil hidden [noinline] @$s3src13test2EvaluateyS2d_AA9Test2BaseCtF : $@convention(thin) (Double, @guaranteed Test2Base) -> Double {
// CHECK2-NOT: differentiable_function
// CHECK2: } // end sil function '$s3src13test2EvaluateyS2d_AA9Test2BaseCtF'

// CHECK2: // specialized test2UseConverted(_:_:_:)
// CHECK2: sil shared [noinline] @$s3src17test2UseConvertedyS2d_AA12Test2DerivedCS2d_ADYktYjrXEtF029$s3src13test2EvaluateyS2d_AA9E7BaseCtFSdADSdIgygd_0ghi1_jekL9FTJfSUpSrSdADS3dIegyd_Igygdo_0ghi1_jekl4FTJrnO0SdADS3dIegyd_Igygdo_Tf1nna_n : $@convention(thin) (Double, @guaranteed Test2Derived) -> Double {
// CHECK2-NOT: differentiable_function
// CHECK2: } // end sil function '$s3src17test2UseConvertedyS2d_AA12Test2DerivedCS2d_ADYktYjrXEtF029$s3src13test2EvaluateyS2d_AA9E7BaseCtFSdADSdIgygd_0ghi1_jekL9FTJfSUpSrSdADS3dIegyd_Igygdo_0ghi1_jekl4FTJrnO0SdADS3dIegyd_Igygdo_Tf1nna_n'

public func test2Entry(_ x: Double, _ context: Test2Derived) -> Double {
  test2UseConverted(x, context, test2Evaluate)
}

@inline(never)
func test3Evaluate(
  _ x: Double,
  _ function: @differentiable(reverse) (Double) -> Double
) -> Double {
  gradient(at: x, of: function)
}

@inline(never)
func test3Forward<T>(
  _ x: T,
  _ body: (T, @differentiable(reverse) (Double) -> Double) -> T
) -> T {
  body(x, square)
}

// CHECK3: // test3Entry(_:)
// CHECK3: sil @$s3src10test3EntryyS2dF : $@convention(thin) (Double) -> Double {
// CHECK3-NOT: differentiable_function
// CHECK3: } // end sil function '$s3src10test3EntryyS2dF'

// CHECK3: // specialized test3Evaluate(_:_:)
// CHECK3: sil shared [noinline] @$s3src13test3EvaluateyS2d_S2dYjrXEtF18$s3src6squareyS2dFS2dIgyd_0dE8FTJfSpSrS4dIegyd_Igydo_0de4FTJrgH0S4dIegyd_Igydo_Tf1na_n : $@convention(thin) (Double) -> Double {
// CHECK3-NOT: differentiable_function
// CHECK3: } // end sil function '$s3src13test3EvaluateyS2d_S2dYjrXEtF18$s3src6squareyS2dFS2dIgyd_0dE8FTJfSpSrS4dIegyd_Igydo_0de4FTJrgH0S4dIegyd_Igydo_Tf1na_n'

// CHECK3: // specialized test3Forward<A>(_:_:)
// CHECK3: sil shared [noinline] @$s3src12test3Forwardyxx_xx_S2dYjrXEtXEtlFSd_Tg5019$sS3dIrgyd_SdIgygd_ef1_G57Iegngr_TR026$s3src13test3EvaluateyS2d_C7YjrXEtFTf3nnnpf_nTf1nc_n : $@convention(thin) (Double) -> Double {
// CHECK3-NOT: differentiable_function
// CHECK3: } // end sil function '$s3src12test3Forwardyxx_xx_S2dYjrXEtXEtlFSd_Tg5019$sS3dIrgyd_SdIgygd_ef1_G57Iegngr_TR026$s3src13test3EvaluateyS2d_C7YjrXEtFTf3nnnpf_nTf1nc_n'

public func test3Entry(_ x: Double) -> Double {
  test3Forward(x, test3Evaluate)
}

@inline(never)
func test4Evaluate<T, R>(
  _ x: T,
  _ function: @differentiable(reverse) (T) -> R
) -> T.TangentVector
where
  T: Differentiable,
  R: Differentiable & FloatingPoint,
  R == R.TangentVector
{
  gradient(at: x, of: function)
}

@inline(__always)
func test4Forward<T, R>(
  _ x: T,
  _ function: @escaping @differentiable(reverse) (T) -> R
) -> T.TangentVector
where
  T: Differentiable,
  R: Differentiable & FloatingPoint,
  R == R.TangentVector
{
  test4Evaluate(x, function)
}

// CHECK4: // test4Entry(_:)
// CHECK4: sil @$s3src10test4EntryyS2dF : $@convention(thin) (Double) -> Double {
// CHECK4-NOT: differentiable_function
// CHECK4: } // end sil function '$s3src10test4EntryyS2dF'

// CHECK4: // specialized test4Evaluate<A, B>(_:_:)
// CHECK4: sil shared [noinline] @$s3src13test4Evaluatey13TangentVectorQzx_q_xYjrXEt16_Differentiation14DifferentiableRzSFR_AeFR_AceFPQy_Rs_r0_lFSd_SdTg5011$sS2dIegyd_i24Iegnr_TR18$s3src6squareyI10FTf3nnpf_nxq_Ri_zRi1_zRi0_zRi__Ri1__Ri0__r0_lyS2dIsegnr_0h3S4dj28_Iegydo_S2dxq_Ri_zRi1_zRi0_zq2__r2__s7__r0_lyi32Isegnr_Iegnro_TR25$s3src6squareyI17FTJfSpSrTf3nnpf_nxq_xq_Ri_zRi1_zRi0_zRi__Ri1__Ri0__r0_lyq0_q1_Isegnr_Ri_zRi1_zRi0_zRi__Ri1__Ri0__Ri_0_Ri1_0_Ri0_0_Ri_1_Ri1_1_Ri0_1_r2_lyS4dIsegnro_0hnj1_o1_p1_q2_zr2_zs2_zq2__r2__s2__t1_uiv1_w1_xi4FTJrZ11SrTf3nnpf_nxq_xq_Ri_zRi1_zRi0_zRi__Ri1__Ri0__r0_lyq0_q1_Isegnr_Ri_zRi1_zRi0_zRi__Ri1__Ri0__Ri_0_Ri1_0_Ri0_0_Ri_1_Ri1_1_Ri0_1_r2_lyS4dIsegnro_Tf1na_n : $@convention(thin) (Double) -> Double {
// CHECK4-NOT: differentiable_function
// CHECK4: } // end sil function '$s3src13test4Evaluatey13TangentVectorQzx_q_xYjrXEt16_Differentiation14DifferentiableRzSFR_AeFR_AceFPQy_Rs_r0_lFSd_SdTg5011$sS2dIegyd_i24Iegnr_TR18$s3src6squareyI10FTf3nnpf_nxq_Ri_zRi1_zRi0_zRi__Ri1__Ri0__r0_lyS2dIsegnr_0h3S4dj28_Iegydo_S2dxq_Ri_zRi1_zRi0_zq2__r2__s7__r0_lyi32Isegnr_Iegnro_TR25$s3src6squareyI17FTJfSpSrTf3nnpf_nxq_xq_Ri_zRi1_zRi0_zRi__Ri1__Ri0__r0_lyq0_q1_Isegnr_Ri_zRi1_zRi0_zRi__Ri1__Ri0__Ri_0_Ri1_0_Ri0_0_Ri_1_Ri1_1_Ri0_1_r2_lyS4dIsegnro_0hnj1_o1_p1_q2_zr2_zs2_zq2__r2__s2__t1_uiv1_w1_xi4FTJrZ11SrTf3nnpf_nxq_xq_Ri_zRi1_zRi0_zRi__Ri1__Ri0__r0_lyq0_q1_Isegnr_Ri_zRi1_zRi0_zRi__Ri1__Ri0__Ri_0_Ri1_0_Ri0_0_Ri_1_Ri1_1_Ri0_1_r2_lyS4dIsegnro_Tf1na_n'

public func test4Entry(_ x: Double) -> Double {
  test4Forward(x, square)
}

@inline(never)
@differentiable(reverse, wrt: x)
func test5Evaluate(_ x: Double, _ context: Test2Base) -> Double {
  (x * x + 1) * context.value
}

@inline(never)
func test5UseConvertedVJP(
  _ x: Double,
  _ context: Test2Derived,
  _ function: @differentiable(reverse)
    (Double, @noDerivative Test2Derived) -> Double
) -> (value: Double, gradient: Double) {
  valueWithGradient(at: x) { function($0, context) }
}

// CHECK5: // test5Entry(_:_:)
// CHECK5: sil @$s3src10test5EntryySd5value_Sd8gradienttSd_AA12Test2DerivedCtF : $@convention(thin) (Double, @guaranteed Test2Derived) -> (Double, Double) {
// CHECK5-NOT: differentiable_function
// CHECK5: } // end sil function '$s3src10test5EntryySd5value_Sd8gradienttSd_AA12Test2DerivedCtF'

// CHECK5: // test5Evaluate(_:_:)
// CHECK5: sil hidden [noinline] @$s3src13test5EvaluateyS2d_AA9Test2BaseCtF : $@convention(thin) (Double, @guaranteed Test2Base) -> Double {
// CHECK5-NOT: differentiable_function
// CHECK5: } // end sil function '$s3src13test5EvaluateyS2d_AA9Test2BaseCtF'

// CHECK5: // specialized test5UseConvertedVJP(_:_:_:)
// CHECK5: sil shared [noinline] @$s3src20test5UseConvertedVJPySd5value_Sd8gradienttSd_AA12Test2DerivedCS2d_AFYktYjrXEtF029$s3src13test5EvaluateyS2d_AA9H7BaseCtFSdAFSdIgygd_0jkl1_mhnO9FTJfSUpSrSdAFS3dIegyd_Igygdo_0jkl1_mhno4FTJrqR0SdAFS3dIegyd_Igygdo_Tf1nna_n : $@convention(thin) (Double, @guaranteed Test2Derived) -> (Double, Double) {
// CHECK5-NOT: differentiable_function
// CHECK5: } // end sil function '$s3src20test5UseConvertedVJPySd5value_Sd8gradienttSd_AA12Test2DerivedCS2d_AFYktYjrXEtF029$s3src13test5EvaluateyS2d_AA9H7BaseCtFSdAFSdIgygd_0jkl1_mhnO9FTJfSUpSrSdAFS3dIegyd_Igygdo_0jkl1_mhno4FTJrqR0SdAFS3dIegyd_Igygdo_Tf1nna_n'

public func test5Entry(
  _ x: Double, _ context: Test2Derived
) -> (value: Double, gradient: Double) {
  test5UseConvertedVJP(x, context, test5Evaluate)
}

@inline(never)
func test6Evaluate(
  _ x: Double,
  _ function: @differentiable(reverse) (Double) -> Double
) -> Double {
  gradient(at: x, of: function)
}

@inline(never)
func test6Forward(
  _ x: Double,
  _ function: @differentiable(reverse) (Double) -> Double
) -> Double {
  test6Evaluate(x, function) + test6Evaluate(x + 1, function)
}

// CHECK6: // test6Entry(_:)
// CHECK6: sil @$s3src10test6EntryyS2dF : $@convention(thin) (Double) -> Double {
// CHECK6-NOT: differentiable_function
// CHECK6: } // end sil function '$s3src10test6EntryyS2dF'

// CHECK6: // specialized test6Evaluate(_:_:)
// CHECK6: sil shared [noinline] @$s3src13test6EvaluateyS2d_S2dYjrXEtF18$s3src6squareyS2dFS2dIgyd_0dE8FTJfSpSrS4dIegyd_Igydo_0de4FTJrgH0S4dIegyd_Igydo_Tf1na_n : $@convention(thin) (Double) -> Double {
// CHECK6-NOT: differentiable_function
// CHECK6: } // end sil function '$s3src13test6EvaluateyS2d_S2dYjrXEtF18$s3src6squareyS2dFS2dIgyd_0dE8FTJfSpSrS4dIegyd_Igydo_0de4FTJrgH0S4dIegyd_Igydo_Tf1na_n'

// CHECK6: // specialized test6Forward(_:_:)
// CHECK6: sil shared [noinline] @$s3src12test6ForwardyS2d_S2dYjrXEtF18$s3src6squareyS2dFS2dIgyd_0dE8FTJfSpSrS4dIegyd_Igydo_0de4FTJrgH0S4dIegyd_Igydo_Tf1na_n : $@convention(thin) (Double) -> Double {
// CHECK6-NOT: differentiable_function
// CHECK6: } // end sil function '$s3src12test6ForwardyS2d_S2dYjrXEtF18$s3src6squareyS2dFS2dIgyd_0dE8FTJfSpSrS4dIegyd_Igydo_0de4FTJrgH0S4dIegyd_Igydo_Tf1na_n'

public func test6Entry(_ x: Double) -> Double {
  test6Forward(x, square)
}

@inline(never)
@differentiable(reverse)
func cube(_ x: Double) -> Double {
  x * x * x
}

@inline(never)
func test7Evaluate(
  _ x: Double,
  _ first: @differentiable(reverse) (Double) -> Double,
  _ second: @differentiable(reverse) (Double) -> Double
) -> Double {
  gradient(at: x, of: first) - 3 * gradient(at: x + 2, of: second)
}

// CHECK7: // test7Entry(_:)
// CHECK7: sil @$s3src10test7EntryyS2dF : $@convention(thin) (Double) -> Double {
// CHECK7-NOT: differentiable_function
// CHECK7: } // end sil function '$s3src10test7EntryyS2dF'

// CHECK7: // specialized test7Evaluate(_:_:_:)
// CHECK7: sil shared [noinline] @$s3src13test7EvaluateyS2d_S2dYjrXES2dYjrXEtF18$s3src6squareyS2dFS2dIgyd_0dE8FTJfSpSrS4dIegyd_Igydo_0de4FTJrgH0S4dIegyd_Igydo_ACS2dIgyd_ADS4dIegyd_Igydo_AES4dIegyd_Igydo_Tf1naa_n : $@convention(thin) (Double) -> Double {
// CHECK7-NOT: differentiable_function
// CHECK7: } // end sil function '$s3src13test7EvaluateyS2d_S2dYjrXES2dYjrXEtF18$s3src6squareyS2dFS2dIgyd_0dE8FTJfSpSrS4dIegyd_Igydo_0de4FTJrgH0S4dIegyd_Igydo_ACS2dIgyd_ADS4dIegyd_Igydo_AES4dIegyd_Igydo_Tf1naa_n'

public func test7Entry(_ x: Double) -> Double {
  return test7Evaluate(x, square, square)
}

// CHECK7DISTINCT: // test7DistinctEntry(_:)
// CHECK7DISTINCT: sil @$s3src18test7DistinctEntryyS2dF : $@convention(thin) (Double) -> Double {
// CHECK7DISTINCT-NOT: differentiable_function
// CHECK7DISTINCT: } // end sil function '$s3src18test7DistinctEntryyS2dF'

// CHECK7DISTINCT: // specialized test7Evaluate(_:_:_:)
// CHECK7DISTINCT: sil shared [noinline] @$s3src13test7EvaluateyS2d_S2dYjrXES2dYjrXEtF18$s3src6squareyS2dFS2dIgyd_0dE8FTJfSpSrS4dIegyd_Igydo_0de4FTJrgH0S4dIegyd_Igydo_012$s3src4cubeyE1FS2dIgyd_0jefgH0S4dIegyd_Igydo_0jeigH0S4dIegyd_Igydo_Tf1naa_n : $@convention(thin) (Double) -> Double {
// CHECK7DISTINCT-NOT: differentiable_function
// CHECK7DISTINCT: } // end sil function '$s3src13test7EvaluateyS2d_S2dYjrXES2dYjrXEtF18$s3src6squareyS2dFS2dIgyd_0dE8FTJfSpSrS4dIegyd_Igydo_0de4FTJrgH0S4dIegyd_Igydo_012$s3src4cubeyE1FS2dIgyd_0jefgH0S4dIegyd_Igydo_0jeigH0S4dIegyd_Igydo_Tf1naa_n'

public func test7DistinctEntry(_ x: Double) -> Double {
  test7Evaluate(x, square, cube)
}


// CHECK8: // test8Entry(_:)
// CHECK8: sil @$s3src10test8EntryyS2dF : $@convention(thin) (Double) -> Double {
// CHECK8-NOT: differentiable_function
// CHECK8: } // end sil function '$s3src10test8EntryyS2dF'

// CHECK8: // specialized test8WithSquare(_:)
// CHECK8: sil shared [noinline] @$s3src15test8WithSquareyS4dYjrXEXEF46$s3src10test8EntryyS2dF0B8EvaluateL_yS3dYjrXEFSdTf1c_n : $@convention(thin) (Double) -> Double {
// CHECK8-NOT: differentiable_function
// CHECK8: } // end sil function '$s3src15test8WithSquareyS4dYjrXEXEF46$s3src10test8EntryyS2dF0B8EvaluateL_yS3dYjrXEFSdTf1c_n'

// CHECK8: // specialized test8Evaluate #1 (_:) in test8Entry(_:)
// CHECK8: sil private [closure] [noinline] @$s3src10test8EntryyS2dF0B8EvaluateL_yS3dYjrXEF18$s3src6squareyS2dFS2dIgyd_0eF8FTJfSpSrS4dIegyd_Igydo_0ef4FTJrhI0S4dIegyd_Igydo_Tf1an_n : $@convention(thin) (Double) -> Double {
// CHECK8-NOT: differentiable_function
// CHECK8: } // end sil function '$s3src10test8EntryyS2dF0B8EvaluateL_yS3dYjrXEF18$s3src6squareyS2dFS2dIgyd_0eF8FTJfSpSrS4dIegyd_Igydo_0ef4FTJrhI0S4dIegyd_Igydo_Tf1an_n'

@inline(never)
func test8WithSquare(
  _ body: (@differentiable(reverse) (Double) -> Double) -> Double
) -> Double {
  body(square)
}

public func test8Entry(_ x: Double) -> Double {
  @inline(never)
  func test8Evaluate(
    _ function: @differentiable(reverse) (Double) -> Double
  ) -> Double {
    gradient(at: x, of: function)
  }

  return test8WithSquare(test8Evaluate)
}

// https://github.com/swiftlang/swift/issues/95723
// The two conversions of test9Scale share the same VJP root. Its argument
// thunks determine whether the tag is nil or contains a nil boxed as Any.
@differentiable(reverse, wrt: x)
@inline(never)
func test9Scale(_ x: Float, _ tag: Any?) -> Float {
  tag == nil ? x : 7 * x
}

// Each component has one thunk for the direct conversion and two for the boxed one.
// CHECK9-DAG: sil shared [noinline] @$s3src10test9Slope{{.*}}Tf1aTJV_n : $@convention(thin) () -> Float
// CHECK9-DAG: sil shared [noinline] @$s3src10test9Slope{{.*}}Tf1aTTJJVV_n : $@convention(thin) () -> Float
@inline(never)
func test9Slope(
  _ f: @escaping @differentiable(reverse) (Float, @noDerivative Int?) -> Float
) -> Float {
  gradient(at: Float(1)) { f($0, nil) }
}

@inline(never)
func test9Entry(
  _ f: @escaping @differentiable(reverse) (Float, @noDerivative Any?) -> Float
) -> (Float, Float) {
  (test9Slope(f), test9Slope(f as @differentiable(reverse) (Float, @noDerivative Any) -> Float))
}

private struct Test1Value: Test1Protocol {
  let x: Double

  func value() -> Double { x }
}

var tests = TestSuite("DifferentiableFunctionSpecialization")

tests.test("Test1") {
  for x in [-3.0, 0.0, 2.0, 5.0] {
    expectEqual(2 * x, test1Entry(Test1Value(x: x)))
  }
}

tests.test("Test2") {
  for contextValue in [-2.0, 7.0] {
    let context = Test2Derived(contextValue)
    for x in [-3.0, 0.0, 2.0, 5.0] {
      expectEqual(x * x + contextValue, test2Entry(x, context))
    }
  }
}

tests.test("Test3") {
  for x in [-3.0, 0.0, 2.0, 5.0] {
    expectEqual(2 * x, test3Entry(x))
  }
}

tests.test("Test4") {
  for x in [-3.0, 0.0, 2.0, 5.0] {
    expectEqual(2 * x, test4Entry(x))
  }
}

tests.test("Test5") {
  for contextValue in [-2.0, 0.0, 3.0] {
    let context = Test2Derived(contextValue)
    for x in [-3.0, 0.0, 2.0, 5.0] {
      let result = test5Entry(x, context)
      expectEqual((x * x + 1) * contextValue, result.value)
      expectEqual(2 * x * contextValue, result.gradient)
    }
  }
}

tests.test("Test6") {
  for x in [-3.0, 0.0, 2.0, 5.0] {
    expectEqual(2 * x + 2 * (x + 1), test6Entry(x))
  }
}

tests.test("Test7") {
  for x in [-3.0, 0.0, 2.0, 5.0] {
    expectEqual(2 * x - 6 * (x + 2), test7Entry(x))
  }
}

tests.test("Test7Distinct") {
  for x in [-3.0, 0.0, 2.0, 5.0] {
    expectEqual(2 * x - 9 * (x + 2) * (x + 2), test7DistinctEntry(x))
  }
}

tests.test("Test8") {
  for x in [-3.0, 0.0, 2.0, 5.0] {
    expectEqual(2 * x, test8Entry(x))
  }
}

tests.test("Test9") {
  let (direct, boxed) = test9Entry(test9Scale)
  expectEqual(1, direct)
  expectEqual(7, boxed)
}

runAllTests()
