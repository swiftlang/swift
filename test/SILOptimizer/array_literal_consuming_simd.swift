// RUN: %target-swift-frontend -emit-sil -O -module-name main -enable-experimental-feature CollectionLiteralsWithOwnership %s | %FileCheck %s

// REQUIRES: swift_feature_CollectionLiteralsWithOwnership

// A SIMD array literal uses the SIMD ExpressibleByConsumingArrayLiteral
// initializer, which stores each element directly into the vector. After
// optimization, no intermediate array is allocated and no closures remain.

// CHECK-LABEL: sil {{.*}}@$s4main10makeVectorys5SIMD4VySfGSf_SftF :
// CHECK-NOT: alloc_ref
// CHECK-NOT: alloc_stack
// CHECK-NOT: partial_apply
// CHECK-NOT: apply
// CHECK: builtin "insertelement_Vec4xFPIEEE32_FPIEEE32_Int32"
// CHECK-NOT: alloc_ref
// CHECK-NOT: apply
// CHECK: return
// CHECK: } // end sil function '$s4main10makeVectorys5SIMD4VySfGSf_SftF'
@available(SwiftStdlib 6.6, *)
public func makeVector(_ a: Float, _ b: Float) -> SIMD4<Float> {
  [a, b, a + b, a * b]
}
