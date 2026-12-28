// REQUIRES: executable_test
// RUN: %target-run-simple-swift(-Onone) | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -O -module-name Test %s -o /dev/null \
// RUN:   -Xllvm -sil-print-after=autodiff-closure-specialization -Xllvm -sil-print-functions=FTJr \
// RUN:   2>&1 | %FileCheck %s --check-prefix=ADCS

// https://github.com/swiftlang/swift/issues/95724
// Both VJPs return the same pullback closure and capture the same root closure.
// ADCS must distinguish the two ways of converting its result to Any?.

import _Differentiation

func capture(_ tag: Int?) -> () -> Int? { { tag } }

func pullback(_ tag: @escaping () -> Any?) -> (Float) -> Float {
  { seed in tag() == nil ? seed : 7 * seed }
}

func f(_ x: Float, _ y: Float, _ tag: Int?) -> Float {
  (tag == nil ? x : 7 * x) + 7 * y
}

// Converting Int? directly to Any? preserves nil.
// ADCS-LABEL: sil {{.*}} @$s4Test1fyS2f_SfSiSgtFTJrSUUpSr :
// ADCS:       [[X:%.*]] = function_ref @$s4Test8pullback{{.*}}7capture{{.*}}Tf1nET_n :
// ADCS-NEXT:  [[DX:%.*]] = partial_apply [callee_guaranteed] [[X]](%2)
// ADCS-NEXT:  tuple ({{%[0-9]+}}, [[DX]])
@derivative(of: f, wrt: x)
func vjpX(_ x: Float, _ y: Float, _ tag: Int?)
  -> (value: Float, pullback: (Float) -> Float) {
  (f(x, y, tag), pullback(capture(tag)))
}

// Going through Any first boxes nil, so the outer optional always has a value.
// ADCS-LABEL: sil {{.*}} @$s4Test1fyS2f_SfSiSgtFTJrUSUpSr :
// ADCS:       [[Y:%.*]] = function_ref @$s4Test8pullback{{.*}}7capture{{.*}}Tf1nETT_n :
// ADCS-NEXT:  [[DY:%.*]] = partial_apply [callee_guaranteed] [[Y]](%2)
// ADCS-NEXT:  tuple ({{%[0-9]+}}, [[DY]])
@derivative(of: f, wrt: y)
func vjpY(_ x: Float, _ y: Float, _ tag: Int?)
  -> (value: Float, pullback: (Float) -> Float) {
  let erased: () -> Any = capture(tag)
  return (f(x, y, tag), pullback(erased))
}

// CHECK: 1.0 7.0
print(gradient(at: Float(1)) { f($0, 1, nil) },
      gradient(at: Float(1)) { f(1, $0, nil) })
