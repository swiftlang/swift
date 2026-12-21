// RUN: %target-swift-frontend -Xllvm -sil-print-types -emit-sil %s | %FileCheck %s

// REQUIRES: optimized_stdlib

import _Differentiation

// Nothing special for throwing functions
@differentiable(reverse)
func throwing(input: Float) throws -> Float {
    return input
}

@differentiable(reverse)
// CHECK-LABEL: s5throw8catching5inputS2f_tFTJrSpSr
func catching(input: Float) -> Float {
  do {
    // Call VJP and wrap the pullback result into Optional
    // CHECK:   try_apply {{.*}} : $@convention(thin) (Float) -> (Float, @owned @callee_guaranteed (Float) -> Float, @error any Error), normal [[BB_NORM:.*]], error [[BB_ERROR:.*]] //
    // CHECK: [[BB_NORM]](%[[VWP:.*]] : $(Float, @callee_guaranteed (Float) -> Float))
    // CHECK:   %[[VALUE:.*]] = tuple_extract %[[VWP]] : $(Float, @callee_guaranteed (Float) -> Float), 0
    // CHECK:   %[[CALLEE_PULLBACK:.*]] = tuple_extract %[[VWP]] : $(Float, @callee_guaranteed (Float) -> Float), 1
    // CHECK:   %[[OPT_PULLBACK:.*]] = enum $Optional<@callee_guaranteed (Float) -> Float>, #Optional.some!enumelt, %[[CALLEE_PULLBACK]] : $@callee_guaranteed (Float) -> Float
    // CHECK:   %[[NORMAL_PAYLOAD:.*]] = tuple (%[[OPT_PULLBACK]] : $Optional<@callee_guaranteed (Float) -> Float>)
    // CHECK:   enum $_AD__$s5throw8catching5inputS2f_tF_bb1__Pred__src_0_wrt_0, #_AD__$s5throw8catching5inputS2f_tF_bb1__Pred__src_0_wrt_0.bb0!enumelt, %[[NORMAL_PAYLOAD]] : $(_: Optional<@callee_guaranteed (Float) -> Float>)
    // CHECK:   br [[BB_RET:.*]](%[[VALUE]] : $Float
    // CHECK: [[BB_ERROR]](%[[ERROR:.*]] : $any Error):
    // CHECK:   %[[OPT_NOPULLBACK:.*]] = enum $Optional<@callee_guaranteed (Float) -> Float>, #Optional.none!enumelt
    // CHECK:   %[[ERROR_PAYLOAD:.*]] = tuple (%[[OPT_NOPULLBACK]] : $Optional<@callee_guaranteed (Float) -> Float>)
    // CHECK:   enum $_AD__$s5throw8catching5inputS2f_tF_bb3__Pred__src_0_wrt_0, #_AD__$s5throw8catching5inputS2f_tF_bb3__Pred__src_0_wrt_0.bb0!enumelt, %[[ERROR_PAYLOAD]] : $(_: Optional<@callee_guaranteed (Float) -> Float>)
    // CHECK:   br [[BB_RET]]
    // CHECK: [[BB_RET]](%[[RETVAL:[0-9]*]] : $Float,
    // CHECK:   %[[PULLBACK_REF:[0-9]+]] = function_ref @$s5throw8catching5inputS2f_tFTJpSpSr
    // CHECK:   %[[PULLBACK_CLOSURE:[0-9]+]] = partial_apply [callee_guaranteed] %[[PULLBACK_REF]](%{{.*}}) : $@convention(thin)
    // CHECK:   %[[RET_VWP:[0-9]+]] = tuple (%[[RETVAL]] : $Float, %[[PULLBACK_CLOSURE]] : $@callee_guaranteed (Float) -> Float)
    // CHECK:   return %[[RET_VWP]] : $(Float, @callee_guaranteed (Float) -> Float)
    return try throwing(input: input)
  } catch {
    return 0.0
  }
}

// See if pullback correctly unwraps the Optional
// CHECK-LABEL: sil {{.*}} @$s5throw8catching5inputS2f_tFTJpSpSr
// CHECK: bb0(%[[SEED:.*]] : $Float, %{{.*}} : $_AD__{{.*}}):
// CHECK:   %[[ZERO:.*]] = float_literal $Builtin.FPIEEE32, 0x0
// CHECK:   %[[OPT_PULLBACK:.*]] = tuple_extract %{{.*}} : $(_: Optional<@callee_guaranteed (Float) -> Float>), 0
// The phi of the merge block is "unwrapped": it passes the Optional instead of the 1-element tuple.
// CHECK:   br [[BB_UNWRAP:bb[0-9]+]](%[[OPT_PULLBACK]] : $Optional<@callee_guaranteed (Float) -> Float>)
// CHECK: [[BB_UNWRAP]](%[[PHI_PULLBACK:.*]] : $Optional<@callee_guaranteed (Float) -> Float>):
// CHECK:   switch_enum %[[PHI_PULLBACK]] : $Optional<@callee_guaranteed (Float) -> Float>, case #Optional.some!enumelt: [[BB_NORMAL:.*]], case #Optional.none!enumelt: [[BB_ERROR:.*]] //
// CHECK: [[BB_NORMAL]](%[[PULLBACK:.*]] : $@callee_guaranteed (Float) -> Float)
// Call pullback (with the incoming adjoint seed) and accumulate adjoints
// CHECK:   %[[CALLEE_ADJ:.*]] = apply %[[PULLBACK]](%[[SEED]]) : $@callee_guaranteed (Float) -> Float
// CHECK:   %[[FLOAT_CALLEE_ADJ:.*]] = struct_extract %[[CALLEE_ADJ]] : $Float, #Float._value
// CHECK:   %[[NEW_FLOAT_ADJ:.*]] = builtin "fadd_FPIEEE32"(%[[FLOAT_CALLEE_ADJ]] : $Builtin.FPIEEE32, %[[ZERO]] : $Builtin.FPIEEE32) : $Builtin.FPIEEE32
// CHECK:   br [[BB_MERGE:bb[0-9]+]](%[[NEW_FLOAT_ADJ]] : $Builtin.FPIEEE32)
// CHECK: [[BB_ERROR]]:
// Just forward the zero adjoint w/o any accumulation
// CHECK:   br [[BB_MERGE]](%[[ZERO]] : $Builtin.FPIEEE32)
// The `struct $Float` of the adjoints is sunk into the merge block.
// CHECK: [[BB_MERGE]](%[[ADJ:.*]] : $Builtin.FPIEEE32):
// CHECK:   %[[RET:.*]] = struct $Float (%[[ADJ]] : $Builtin.FPIEEE32)
// CHECK:   return %[[RET]] : $Float
