// RUN: %target-swift-emit-silgen -enable-sil-opaque-values -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s --check-prefix=LOWERED

func make<T>() -> T { fatalError() }

// CHECK-LABEL: sil hidden [ossa] [opaque] @$s4main6callerxxQp_tyRvzlF :
// CHECK:         [[RESULT:%.*]] = apply {{%.*}}<(repeat each U)>() : $@convention(thin) <τ_0_0> () -> @out τ_0_0
// CHECK:         [[BUF:%.*]] = alloc_stack $(repeat each U)
// CHECK:         [[BORROW:%.*]] = store_borrow [[RESULT]] to [[BUF]]
// CHECK:         tuple_pack_element_addr {{%.*}} of [[BORROW]]
// CHECK:         end_borrow [[BORROW]]
// CHECK:         dealloc_stack [[BUF]]
// CHECK:         destroy_value [[RESULT]]
// CHECK-LABEL: } // end sil function '$s4main6callerxxQp_tyRvzlF'

// LOWERED-LABEL: sil hidden @$s4main6callerxxQp_tyRvzlF :
// LOWERED:         [[BUF:%.*]] = alloc_stack $(repeat each U)
// LOWERED:         apply {{%.*}}<(repeat each U)>([[BUF]])
// LOWERED:         [[ELT:%.*]] = tuple_pack_element_addr {{%.*}} of [[BUF]]
// LOWERED:         copy_addr [[ELT]] to [init]
// LOWERED:         destroy_addr [[BUF]]
// LOWERED-LABEL: } // end sil function '$s4main6callerxxQp_tyRvzlF'
func caller<each U>() -> (repeat each U) {
  make()
}
