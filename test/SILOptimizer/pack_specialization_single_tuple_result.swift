// RUN: %target-swift-frontend -module-name test -O -emit-sil -sil-verify-all %s | %FileCheck %s
// RUN: %target-swift-frontend -module-name test -O -emit-ir %s -o /dev/null

// A pack result with a single tuple element is exploded to a single direct
// result of tuple type. The call site must not destructure it as if it were
// a tuple of multiple direct results.

@inline(never)
func make<each T>(_ v: repeat each T) -> (repeat each T) {
  return (repeat each v)
}

// CHECK-LABEL: sil @$s4test6singleySf_SftSfF :
// CHECK:         [[F:%[0-9]+]] = function_ref @$s4test4makeyxxQp_txxQpRvzlFSf_Sft_QP_Tg5Tf8xx_n : $@convention(thin) ((Float, Float)) -> (Float, Float)
// CHECK:         [[R:%[0-9]+]] = apply [[F]]
// CHECK:         return [[R]]
// CHECK:       } // end sil function '$s4test6singleySf_SftSfF'
public func single(_ x: Float) -> (Float, Float) {
  return make((x, x))
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -module-name test -O -emit-sil -sil-verify-all %s > /dev/null
