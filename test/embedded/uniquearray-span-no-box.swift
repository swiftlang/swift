// RUN: %target-swift-emit-ir %s -enable-experimental-feature Embedded -Osize -wmo -parse-as-library -module-name main | %FileCheck %s

// REQUIRES: optimized_stdlib
// REQUIRES: OS=macosx || OS=linux-gnu
// REQUIRES: swift_feature_Embedded

// Taking a span of a local `UniqueArray` must not allocate a heap box for the array variable.

// CHECK-LABEL: define {{.*}}@"$e4main12sumRepeatingys5Int32VADF"(
// CHECK-NOT:     swift_allocObject
// CHECK-NOT:     swift_release
// CHECK:       {{^}}}
public func sumRepeating(_ count: Int32) -> Int32 {
  guard count >= 0 else { return 0 }
  let buf = UniqueArray<UInt8>(repeating: 1, count: Int(count))
  let span = buf.span
  var sum: Int32 = 0
  for i in span.indices {
    sum &+= Int32(span[i])
  }
  return sum
}
