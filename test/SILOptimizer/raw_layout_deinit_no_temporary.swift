// RUN: %target-swift-frontend -Onone -enable-experimental-feature BuiltinModule -enable-experimental-feature RawLayout -parse-as-library -module-name test -emit-sil %s | %FileCheck %s
// RUN: %target-swift-frontend -O -enable-experimental-feature BuiltinModule -enable-experimental-feature RawLayout -parse-as-library -module-name test -emit-sil %s | %FileCheck %s
// RUN: %target-swift-frontend -O -g -enable-library-evolution -enable-experimental-feature BuiltinModule -enable-experimental-feature RawLayout -parse-as-library -module-name test -emit-sil %s | %FileCheck %s
// RUN: %target-swift-frontend -Onone -enable-sil-opaque-values -sil-verify-all -enable-experimental-feature BuiltinModule -enable-experimental-feature RawLayout -parse-as-library -module-name test -emit-sil %s | %FileCheck %s
// RUN: %target-swift-frontend -O -enable-sil-opaque-values -sil-verify-all -enable-experimental-feature BuiltinModule -enable-experimental-feature RawLayout -parse-as-library -module-name test -emit-sil %s | %FileCheck %s
// RUN: %target-swift-frontend -O -g -enable-library-evolution -enable-sil-opaque-values -sil-verify-all -enable-experimental-feature BuiltinModule -enable-experimental-feature RawLayout -parse-as-library -module-name test -emit-sil %s | %FileCheck %s

// REQUIRES: swift_feature_BuiltinModule
// REQUIRES: swift_feature_RawLayout

// The deinit of a generic @_rawLayout type, like Synchronization's _Cell,
// must destroy the value in place. Moving `self` into a temporary first
// requires a dynamically sized stack allocation as large as the value, which
// can overflow the stack for large values.

import Builtin

@frozen
@_rawLayout(like: Value, movesAsLike)
public struct Cell<Value: ~Copyable>: ~Copyable {
  @_transparent
  public var address: UnsafeMutablePointer<Value> {
    unsafe UnsafeMutablePointer<Value>(rawAddress)
  }

  @usableFromInline
  @_transparent
  internal var rawAddress: Builtin.RawPointer {
    Builtin.addressOfRawLayout(self)
  }

  @_transparent
  public init(_ initialValue: consuming Value) {
    unsafe address.initialize(to: initialValue)
  }

  // CHECK-LABEL: sil {{.*}}@$s4test4CellVAARi_zrlEfD :
  // CHECK:       bb0(%0 : $*Cell<Value>):
  // CHECK-NOT:     alloc_stack
  // CHECK-NOT:     copy_addr
  // CHECK:         builtin "addressOfRawLayout"<Cell<Value>>({{%[0-9]+}})
  // CHECK-NOT:     alloc_stack
  // CHECK-LABEL: } // end sil function '$s4test4CellVAARi_zrlEfD'
  deinit {
    unsafe address.deinitialize(count: 1)
  }
}
