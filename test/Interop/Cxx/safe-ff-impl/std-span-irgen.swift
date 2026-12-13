// A safe `@cxx @implementation` function that takes a `std::span` is a Swift
// function that takes a span, a pointer and a count. Its generated peer
// defines the C++ function and passes the pointer and the size of the
// `std::span` on. No macro plugin is needed.

// RUN: %target-swift-emit-ir \
// RUN:   -module-name main \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -std=c++20 \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl
// REQUIRES: std_span

import StdSpan


// The name of the C++ function has the standard library's name of the span,
// and the ABI decides how the span is passed.

// int sumSpan(ConstSpanOfInt s);
// CHECK: define {{.*}}swiftcc i32 @"$s4main7sumSpanys5Int32Vs0C0Vys4CellVyADGGF"(ptr %0, i{{32|64}} %1)
// CHECK-LABEL: define {{.*}}i32 @{{_Z7sumSpan|"\?sumSpan@@}}{{.*}}span{{.*}}(
// CHECK: call swiftcc i32 @"$s4main7sumSpanys5Int32Vs0C0Vys4CellVyADGGF"(ptr {{.*}}, i{{32|64}} {{.*}})
@cxx @implementation
public func sumSpan(_ s: Span<Cell<CInt>>) -> CInt { CInt(s.count) }

// void fillSpan(SpanOfInt s, int value);
// CHECK: define {{.*}}swiftcc void @"$s4main8fillSpanyys0C0Vys11MutableCellVys5Int32VGG_AHtF"(ptr %0, i{{32|64}} %1, i32 %2)
// CHECK-LABEL: define {{.*}}void @{{_Z8fillSpan|"\?fillSpan@@}}{{.*}}span{{.*}}(
// CHECK: call swiftcc void @"$s4main8fillSpanyys0C0Vys11MutableCellVys5Int32VGG_AHtF"(ptr {{.*}}, i{{32|64}} {{.*}}, i32 {{.*}})
@cxx @implementation
public func fillSpan(_ s: Span<MutableCell<CInt>>, _ value: CInt) {
  if !s.isEmpty { s[0].value = value }
}

// For a virtual method the peer passes the object on as `self`.

extension Shape {
  // virtual int Shape::area(ConstSpanOfInt s) const, the key function.
  // CHECK-LABEL: define {{.*}}i32 @{{_ZNK5Shape4area|"\?area@Shape@@}}{{.*}}span{{.*}}(ptr %0,
  // CHECK: call swiftcc i32 @"$sSo5ShapeV4mainE4areays5Int32Vs4SpanVys4CellVyAFGGF"(ptr {{.*}}, i{{32|64}} {{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5ShapeV4mainE4areays5Int32Vs4SpanVys4CellVyAFGGF"(ptr %0, i{{32|64}} %1, ptr {{.*}}swiftself {{.*}}%2)
  @cxx @implementation
  public func area(_ s: Span<Cell<CInt>>) -> CInt { sides }
}
