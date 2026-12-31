// RUN: %target-swift-emit-silgen -enable-sil-opaque-values -sil-verify-all -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s --check-prefix=LOWERED

// A closure whose result type is generic and is instantiated with a tuple that
// contains a pack expansion returns that tuple as one opaque value. The epilog
// block must take it as one argument, not one argument per tuple element.

func call<N>(_ body: () -> N) -> N { body() }

// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4main6singleyxxQp_q_txxQp_t_q_tRvzr0_lFxxQp_q_tyXEfU_ :
// CHECK:         [[RESULT:%.*]] = load [take] {{%.*}}
// CHECK:         return [[RESULT]]
// CHECK-LABEL: } // end sil function '$s4main6singleyxxQp_q_txxQp_t_q_tRvzr0_lFxxQp_q_tyXEfU_'

// LOWERED-LABEL: sil private [closure] @$s4main6singleyxxQp_q_txxQp_t_q_tRvzr0_lFxxQp_q_tyXEfU_ :
// LOWERED:         bb0([[OUT:%.*]] : $*(repeat each T, U), {{.*}}):
// LOWERED:         copy_addr [take] {{%.*}} to [init] [[OUT]]
// LOWERED-LABEL: } // end sil function '$s4main6singleyxxQp_q_txxQp_t_q_tRvzr0_lFxxQp_q_tyXEfU_'
func single<each T, U>(_ t: (repeat each T), _ u: U) -> (repeat each T, U) {
  call { (repeat each t, u) }
}

// Two returns: the epilog block survives and carries the tuple as an argument.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4main10twoReturnsyxxQp_q_txxQp_t_q_SbtRvzr0_lFxxQp_q_tyXEfU_ :
// CHECK:         [[RESULT1:%.*]] = load [take] {{%.*}}
// CHECK:         br [[EPILOG:bb[0-9]+]]([[RESULT1]])
// CHECK:         [[RESULT2:%.*]] = load [take] {{%.*}}
// CHECK:         br [[EPILOG]]([[RESULT2]])
// CHECK:       [[EPILOG]]([[RESULT:%.*]] : @owned $(repeat each T, U)):
// CHECK:         return [[RESULT]]
// CHECK-LABEL: } // end sil function '$s4main10twoReturnsyxxQp_q_txxQp_t_q_SbtRvzr0_lFxxQp_q_tyXEfU_'

// LOWERED-LABEL: sil private [closure] @$s4main10twoReturnsyxxQp_q_txxQp_t_q_SbtRvzr0_lFxxQp_q_tyXEfU_ :
// LOWERED:         bb0([[OUT:%.*]] : $*(repeat each T, U), {{.*}}):
// LOWERED:         copy_addr [take] {{%.*}} to [init] [[OUT]]
// LOWERED:         copy_addr [take] {{%.*}} to [init] [[OUT]]
// LOWERED-LABEL: } // end sil function '$s4main10twoReturnsyxxQp_q_txxQp_t_q_SbtRvzr0_lFxxQp_q_tyXEfU_'
func twoReturns<each T, U>(_ t: (repeat each T), _ u: U, _ c: Bool) -> (repeat each T, U) {
  call { () -> (repeat each T, U) in
    if c { return (repeat each t, u) }
    return (repeat each t, u)
  }
}

// Only the inner tuple holds a pack expansion: the outer tuple is still split.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4main6nestedyxxQp_q_t_q0_txxQp_t_q_q0_tRvzr1_lFxxQp_q_t_q0_tyXEfU_ :
// CHECK:         [[INNER:%.*]] = load [take] {{%.*}}
// CHECK:         [[V:%.*]] = copy_value
// CHECK:         [[OUTER:%.*]] = tuple ([[INNER]], [[V]])
// CHECK:         return [[OUTER]]
// CHECK-LABEL: } // end sil function '$s4main6nestedyxxQp_q_t_q0_txxQp_t_q_q0_tRvzr1_lFxxQp_q_t_q0_tyXEfU_'

// LOWERED-LABEL: sil private [closure] @$s4main6nestedyxxQp_q_t_q0_txxQp_t_q_q0_tRvzr1_lFxxQp_q_t_q0_tyXEfU_ :
// LOWERED:         bb0([[OUT:%.*]] : $*((repeat each T, U), V), {{.*}}):
// LOWERED:         [[ELT0:%.*]] = tuple_element_addr [[OUT]], 0
// LOWERED:         copy_addr [take] {{%.*}} to [init] [[ELT0]]
// LOWERED:         [[ELT1:%.*]] = tuple_element_addr [[OUT]], 1
// LOWERED:         copy_addr {{%.*}} to [init] [[ELT1]]
// LOWERED-LABEL: } // end sil function '$s4main6nestedyxxQp_q_t_q0_txxQp_t_q_q0_tRvzr1_lFxxQp_q_t_q0_tyXEfU_'
func nested<each T, U, V>(_ t: (repeat each T), _ u: U, _ v: V) -> ((repeat each T, U), V) {
  call { ((repeat each t, u), v) }
}
