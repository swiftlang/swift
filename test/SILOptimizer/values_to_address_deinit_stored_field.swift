// RUN: %target-swift-frontend -Onone -enable-sil-opaque-values -sil-verify-all -enable-experimental-feature RawLayout -parse-as-library -module-name test -emit-sil %s | %FileCheck %s
// RUN: %target-swift-frontend -O -enable-sil-opaque-values -sil-verify-all -enable-experimental-feature RawLayout -parse-as-library -module-name test -emit-sil %s | %FileCheck %s

// REQUIRES: swift_feature_RawLayout

// Under opaque values, reading a stored field of an address-only `self` in a
// deinit is an access through `value_to_address` of the argument.

@inline(never)
public func borrow<T: ~Copyable>(_: borrowing T) {}

public struct ReadField<T: ~Copyable>: ~Copyable {
  var t: T

  // CHECK-LABEL: sil {{.*}}@$s4test9ReadFieldVAARi_zrlEfD :
  // CHECK:       bb0(%0 : $*ReadField<T>):
  // CHECK-NOT:     alloc_stack
  // CHECK-NOT:     copy_addr
  // CHECK-LABEL: } // end sil function '$s4test9ReadFieldVAARi_zrlEfD'
  deinit { borrow(t) }
}

@_rawLayout(like: Value, movesAsLike)
public struct Atom<Value>: ~Copyable {
  @inline(never)
  public borrowing func load() {}
}

public struct LazyRef<Instance>: ~Copyable {
  var storage: Atom<Instance>

  // CHECK-LABEL: sil {{.*}}@$s4test7LazyRefVfD :
  // CHECK:       bb0(%0 : $*LazyRef<Instance>):
  // CHECK-NOT:     alloc_stack
  // CHECK-NOT:     copy_addr
  // CHECK-LABEL: } // end sil function '$s4test7LazyRefVfD'
  deinit { storage.load() }
}
