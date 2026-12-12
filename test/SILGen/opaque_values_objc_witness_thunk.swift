// RUN: %target-swift-emit-silgen-ossa -o /dev/null -enable-sil-opaque-values %s
// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-sil-opaque-values %s | %FileCheck %s

// REQUIRES: objc_interop

// An imported ObjC method with an address-only parameter, used as a protocol
// witness, gets a foreign-to-native thunk. With opaque values its
// @in_guaranteed parameter is an object rather than an address, so the thunk
// must copy it as a value; it used to emit a copy_addr from the object.

import ObjectiveC

protocol AnyEquatable {
  func isEqual(_ object: Any?) -> Bool
}

// CHECK-LABEL: sil shared [serialized] [thunk] {{.*}}[ossa] [opaque] @$sSo8NSObjectC7isEqualySbypSgFTO : {{.*}} {
// CHECK:       bb0([[OBJECT:%[^,]+]] : @guaranteed $Optional<Any>, {{%[^)]+}} : @guaranteed $NSObject):
// CHECK:         [[COPY:%[^,]+]] = copy_value [[OBJECT]] : $Optional<Any>
// CHECK:         switch_enum [[COPY]] : $Optional<Any>
// CHECK-LABEL: } // end sil function '$sSo8NSObjectC7isEqualySbypSgFTO'
extension NSObject: AnyEquatable {}
