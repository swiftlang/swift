// REQUIRES: executable_test
// RUN: %target-run-simple-swift
// RUN: %target-run-simple-swift(-O)
// RUN: %target-swift-frontend -emit-sil -O -sil-verify-all -module-name src %s -o %t.sil
// RUN: %FileCheck %s < %t.sil

import _Differentiation
import StdlibUnittest

var tests = TestSuite("GenericBranchTracingEnums")

// MARK: - Concrete instantiations of a generic branch tracing enum

// CHECK-LABEL:     {{^}}enum _AD__$s3src6branchyS2f_xmtlF_bb3__Pred__src_0_wrt_0_l_spec_bb2_1_bb1_1_ae1a6633f541337b55a1f7f365d2594d {
// CHECK-NEXT:        case bb2((predecessor: _AD__$s3src6branchyS2f_xmtlF_bb2__Pred__src_0_wrt_0_l<Int>, ()))
// CHECK:             case bb1((predecessor: _AD__$s3src6branchyS2f_xmtlF_bb1__Pred__src_0_wrt_0_l<Int>, (Float, Float)))
// CHECK-LABEL:     {{^}}}
// CHECK-LABEL:     {{^}}enum _AD__$s3src6branchyS2f_xmtlF_bb3__Pred__src_0_wrt_0_l_spec_bb2_1_bb1_1_676b236014c412bb2c7e220afe107f49 {
// CHECK-NEXT:        case bb2((predecessor: _AD__$s3src6branchyS2f_xmtlF_bb2__Pred__src_0_wrt_0_l<String>, ()))
// CHECK:             case bb1((predecessor: _AD__$s3src6branchyS2f_xmtlF_bb1__Pred__src_0_wrt_0_l<String>, (Float, Float)))
// CHECK-LABEL:     {{^}}}

// The concrete VJP returns a pullback that captures an instantiation of the
// original generic branch tracing enum.
@differentiable(reverse, wrt: x)
func branch<T>(_ x: Float, _ type: T.Type) -> Float {
  if x > 0 { return x * x }
  return x + x
}

tests.test("InstantiatedBranchTracingEnums") {
  expectEqual(Float(6), gradient(at: Float(3), of: { branch($0, Int.self) }))
  expectEqual(Float(2), gradient(at: Float(-3), of: { branch($0, Int.self) }))
  expectEqual(Float(8), gradient(at: Float(4), of: { branch($0, String.self) }))
  expectEqual(Float(2), gradient(at: Float(-4), of: { branch($0, String.self) }))
}

// MARK: - Nested branch tracing enums from different instantiations

// Early inlining makes the String and Double VJPs capture the Int instantiation
// of the same generic function's branch tracing enum.
@differentiable(reverse, wrt: x)
public func nestedEnum<T>(_ x: Float, _ type: T.Type, _ flag: Bool) -> Float {
  if T.self == Int.self { return x + x }
  if flag { return nestedEnum(x * x, Int.self, false) }
  return x * x
}


@differentiable(reverse, wrt: x)
public func stringNestedEnum(_ x: Float, _ flag: Bool) -> Float {
  nestedEnum(x, String.self, flag)
}

@differentiable(reverse, wrt: x)
public func doubleNestedEnum(_ x: Float, _ flag: Bool) -> Float {
  nestedEnum(x, Double.self, flag)
}

tests.test("RepeatedNestedInstantiation") {
  for flag in [false, true] {
    for x: Float in [-3, 0, 3] {
      let stringResult = valueWithPullback(at: x, of: { stringNestedEnum($0, flag) })
      let doubleResult = valueWithPullback(at: x, of: { doubleNestedEnum($0, flag) })
      let intResult = valueWithPullback(at: x, of: { nestedEnum($0, Int.self, flag) })
      let scale: Float = flag ? 2 : 1
      let expectedValue = scale * x * x
      let expectedSlope = scale * 2 * x
      precondition(stringResult.value == expectedValue)
      precondition(doubleResult.value == expectedValue)
      precondition(intResult.value == 2 * x)

      for seed: Float in [0, 1, -2, 1] {
        precondition(stringResult.pullback(seed) == expectedSlope * seed)
        precondition(doubleResult.pullback(seed) == expectedSlope * seed)
        precondition(intResult.pullback(seed) == 2 * seed)
      }
    }
  }
}

runAllTests()
