// RUN: %target-swift-frontend -O -emit-assembly %s | %FileCheck %s
// REQUIRES: CPU=arm64

// CHECK-LABEL: testAdd32{{.*}}:
// CHECK-COUNT-8: fadd{{(\.4s|[[:space:]]+v[0-9]+\.4s)}}
// CHECK: ret
public func testAdd32(
  _ a: SIMD32<Float>, _ b: SIMD32<Float>
) -> SIMD32<Float> {
  a + b
}

// CHECK-LABEL: testReplace64{{.*}}:
// CHECK-COUNT-4: {{(bit|bif|bsl)(\.16b|[[:space:]]+v[0-9]+\.16b)}}
// CHECK: ret
public func testReplace64(
  _ a: SIMD64<Int8>, _ b: SIMD64<Int8>, _ mask: SIMDMask<SIMD64<Int8>>
) -> SIMD64<Int8> {
  var result = a
  result.replace(with: b, where: mask)
  return result
}
