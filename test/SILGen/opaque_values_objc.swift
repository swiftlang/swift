// RUN: %target-swift-emit-silgen-ossa -o /dev/null -enable-sil-opaque-values %s
// RUN: %target-swift-emit-silgen -enable-sil-opaque-values -Xllvm -sil-full-demangle %s | %FileCheck %s --check-prefix=CHECK --check-prefix=CHECK-%target-runtime

// REQUIRES: objc_interop

import ObjectiveC

// CHECK-LABEL: sil {{.*}} @$s18opaque_values_objc3fooyyFyypSgcfU_To : {{.*}} {
// CHECK:       {{bb[0-9]+}}([[INSTANCE:%[^,]+]] : @owned $Optional<Any>
// CHECK:         [[GUARANTEED:%[^,]+]] = begin_borrow [[INSTANCE]]
// CHECK:         [[FN:%[^,]+]] = function_ref @$s18opaque_values_objc3fooyyFyypSgcfU_
// CHECK:         apply [[FN]]([[GUARANTEED]])
// CHECK:         end_borrow [[GUARANTEED]]
// CHECK:         destroy_value [[INSTANCE]]
// CHECK-LABEL: } // end sil function '$s18opaque_values_objc3fooyyFyypSgcfU_To'
func foo() {
  objc_setUncaughtExceptionHandler { _ in
  }
}

// CHECK-LABEL: sil {{.*}} @$s18opaque_values_objc11bridgeErrorySbSo8NSObjectC_s0E0_ptF : {{.*}} {
// CHECK:         [[OPENED:%[^,]+]] = open_existential_box_value {{%[^,]+}} to $@opened({{.*}}, any Error) Self
// CHECK:         [[COPY:%[^,]+]] = copy_value [[OPENED]]
// CHECK:         [[ADDR:%[^,]+]] = alloc_stack $@opened({{.*}}, any Error) Self
// CHECK:         store [[COPY]] to [init] [[ADDR]]
// CHECK:         [[BRIDGE:%[^,]+]] = function_ref @$ss27_bridgeAnythingToObjectiveCyyXlxlF
// CHECK:         apply [[BRIDGE]]<@opened({{.*}}, any Error) Self>([[ADDR]])
// CHECK:         destroy_addr [[ADDR]]
// CHECK:         dealloc_stack [[ADDR]]
// CHECK-LABEL: } // end sil function '$s18opaque_values_objc11bridgeErrorySbSo8NSObjectC_s0E0_ptF'
func bridgeError(_ object: NSObject, _ error: any Error) -> Bool {
  return object.isEqual(error)
}
