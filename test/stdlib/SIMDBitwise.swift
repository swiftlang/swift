// RUN: %target-swift-frontend -O -emit-assembly %s | %FileCheck %s
// REQUIRES: CPU=arm64

// Select the generic overload before the vector type is known.
@inline(__always)
func genericAnd<V: SIMD>(_ a: V, _ b: V) -> V
where V.Scalar: FixedWidthInteger {
  a & b
}

// CHECK-LABEL: testAnd32{{.*}}:
// CHECK-COUNT-2: and{{(\.16b|[[:space:]]+v[0-9]+\.16b)}}
// CHECK: ret
public func testAnd32(
  _ a: SIMD32<Int8>, _ b: SIMD32<Int8>
) -> SIMD32<Int8> {
  genericAnd(a, b)
}

@inline(__always)
func genericOr<V: SIMD>(_ a: V, _ b: V) -> V
where V.Scalar: FixedWidthInteger {
  a | b
}

// CHECK-LABEL: testOr64{{.*}}:
// CHECK-COUNT-4: orr{{(\.16b|[[:space:]]+v[0-9]+\.16b)}}
// CHECK: ret
public func testOr64(
  _ a: SIMD64<Int8>, _ b: SIMD64<Int8>
) -> SIMD64<Int8> {
  genericOr(a, b)
}

@inline(__always)
func genericXor<V: SIMD>(_ a: V, _ b: V) -> V
where V.Scalar: FixedWidthInteger {
  a ^ b
}

// CHECK-LABEL: testXor64{{.*}}:
// CHECK-COUNT-4: eor{{(\.16b|[[:space:]]+v[0-9]+\.16b)}}
// CHECK: ret
public func testXor64(
  _ a: SIMD64<Int8>, _ b: SIMD64<Int8>
) -> SIMD64<Int8> {
  genericXor(a, b)
}
