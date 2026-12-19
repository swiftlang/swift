// RUN: %target-swift-emit-silgen -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -target %target-swift-5.9-abi-triple %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -enable-sil-opaque-values -target %target-swift-5.9-abi-triple %s -o /dev/null

struct Holder<each T> {
  let value: (repeat each T)
}

// CHECK-LABEL: sil hidden [ossa] @$s4main3own
// CHECK: [[PACK:%.*]] = alloc_pack
// CHECK: [[ELT:%.*]] = tuple_pack_element_addr
// CHECK: pack_element_set [[ELT]] into {{.*}} of [[PACK]]
// CHECK-NOT: destroy_addr [[ELT]]
// CHECK: apply {{.*}}[[PACK]]{{.*}}@pack_owned
// CHECK-NOT: pack_element_get {{.*}} of [[PACK]]
// CHECK: dealloc_pack [[PACK]]
func own<each T>(_ tuple: (repeat each T)) -> Holder<repeat each T> {
  Holder(value: tuple)
}
