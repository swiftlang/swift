// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types %s -I %S/Inputs -enable-experimental-cxx-interop -target %target-swift-5.8-abi-triple | %FileCheck %s

import POD
import ReferenceCounted

// CHECK-LABEL: sil [ossa] @$s4main11testTrivialyyF : $@convention(thin) () -> ()
// CHECK-NOT: retain
// CHECK-NOT: release
// CHECK: begin_borrow %{{[0-9]+}} : $Empty
// CHECK: copy_value %{{[0-9]+}} : $Empty
// CHECK: end_borrow %{{[0-9]+}} : $Empty
// CHECK: return
// CHECK-LABEL: end sil function '$s4main11testTrivialyyF'
public func testTrivial() {
    let x = Empty.create()
    let t = (x, x, x)
}

// CHECK-LABEL: sil [ossa] @$s4main14testNonTrivialyyF : $@convention(thin) () -> ()
// CHECK:  copy_value %{{[0-9]+}} : $NS.LocalCount
// CHECK:  copy_value %{{[0-9]+}} : $NS.LocalCount
// CHECK:  copy_value %{{[0-9]+}} : $NS.LocalCount
// CHECK: return
// CHECK-LABEL: end sil function '$s4main14testNonTrivialyyF'
public func testNonTrivial() {
    let x = NS.LocalCount.create()
    let t = (x, x, x)
}
