// A safe `@cxx @implementation` function in an extension of a C++ class is a
// method with a Swift symbol. Its generated peer defines the method of the
// class and calls it. No macro plugin is needed.

// RUN: %target-swift-emit-ir \
// RUN:   -module-name main \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s --check-prefixes=CHECK,CHECK-%target-abi

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Methods


extension Stats {
  // static int Stats::sum(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Stats3sumEPKii(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?sum@Stats@@SAHPEBHH@Z"(ptr %0, i32 %1)
  // CHECK: call swiftcc i32 @"$sSo5StatsV4mainE3sumys5Int32Vs4SpanVys4CellVyAFGGFZ"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5StatsV4mainE3sumys5Int32Vs4SpanVys4CellVyAFGGFZ"(ptr %0, i{{32|64}} %1)
  @cxx @implementation
  public static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // static void Stats::fill(int *p, int n, int value);
  // CHECK-SYSV-LABEL: define {{.*}}void @_ZN5Stats4fillEPiii(ptr %0, i32 %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}void @"?fill@Stats@@SAXPEAHHH@Z"(ptr %0, i32 %1, i32 %2)
  // CHECK: call swiftcc void @"$sSo5StatsV4mainE4fillyys4SpanVys11MutableCellVys5Int32VGG_AJtFZ"(
  // CHECK: define {{.*}}swiftcc void @"$sSo5StatsV4mainE4fillyys4SpanVys11MutableCellVys5Int32VGG_AJtFZ"(ptr %0, i{{32|64}} %1, i32 %2)
  @cxx @implementation
  public static func fill(_ p: Span<MutableCell<CInt>>, _ value: CInt) {}

  // Implemented under another Swift name.

  // static int Stats::weighted(const int *p, int n, int weight);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Stats8weightedEPKiii(ptr %0, i32 %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?weighted@Stats@@SAHPEBHHH@Z"(ptr %0, i32 %1, i32 %2)
  // CHECK: call swiftcc i32 @"$sSo5StatsV4mainE5scale6values2bys5Int32Vs4SpanVys4CellVyAHGG_AHtFZ"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5StatsV4mainE5scale6values2bys5Int32Vs4SpanVys4CellVyAHGG_AHtFZ"(ptr %0, i{{32|64}} %1, i32 %2)
  @cxx(weighted) @implementation
  public static func scale(
    values p: Span<Cell<CInt>>, by weight: CInt
  ) -> CInt { 0 }
}

// Overloads, one of them implemented the ordinary way.

extension Stats {
  // static int Stats::total(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Stats5totalEPKii(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?total@Stats@@SAHPEBHH@Z"(ptr %0, i32 %1)
  // CHECK: call swiftcc i32 @"$sSo5StatsV4mainE5totalys5Int32Vs4SpanVys4CellVyAFGGFZ"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5StatsV4mainE5totalys5Int32Vs4SpanVys4CellVyAFGGFZ"(ptr %0, i{{32|64}} %1)
  @cxx @implementation
  public static func total(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // static long long Stats::total(const long long *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i64 @_ZN5Stats5totalEPKxi(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define {{.*}}i64 @"?total@Stats@@SA_JPEB_JH@Z"(ptr %0, i32 %1)
  // CHECK: call swiftcc i64 @"$sSo5StatsV4mainE5totalys5Int64Vs4SpanVys4CellVyAFGGFZ"(
  // CHECK: define {{.*}}swiftcc i64 @"$sSo5StatsV4mainE5totalys5Int64Vs4SpanVys4CellVyAFGGFZ"(ptr %0, i{{32|64}} %1)
  @cxx @implementation
  public static func total(_ p: Span<Cell<CLongLong>>) -> CLongLong { 0 }

  // static int Stats::total(int x);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Stats5totalEi(i32 %0)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?total@Stats@@SAHH@Z"(i32 %0)
  @cxx @implementation
  public static func total(_ x: CInt) -> CInt { 0 }
}

// A nested class and a class in a namespace.

extension Stats.Nested {
  // static int Stats::Nested::sum(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Stats6Nested3sumEPKii(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?sum@Nested@Stats@@SAHPEBHH@Z"(ptr %0, i32 %1)
  // CHECK: call swiftcc i32 @"$sSo5StatsV6NestedV4mainE3sumys5Int32Vs4SpanVys4CellVyAHGGFZ"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5StatsV6NestedV4mainE3sumys5Int32Vs4SpanVys4CellVyAHGGFZ"(ptr %0, i{{32|64}} %1)
  @cxx @implementation
  public static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

extension Geometry.Shape {
  // static int Geometry::Shape::area(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN8Geometry5Shape4areaEPKii(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?area@Shape@Geometry@@SAHPEBHH@Z"(ptr %0, i32 %1)
  // CHECK: call swiftcc i32 @"$sSo8GeometryO5ShapeV4mainE4areays5Int32Vs4SpanVys4CellVyAHGGFZ"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo8GeometryO5ShapeV4mainE4areays5Int32Vs4SpanVys4CellVyAHGGFZ"(ptr %0, i{{32|64}} %1)
  @cxx @implementation
  public static func area(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

// A foreign reference type.

extension Node {
  // static int Node::sum(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN4Node3sumEPKii(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?sum@Node@@SAHPEBHH@Z"(ptr %0, i32 %1)
  // CHECK: call swiftcc i32 @"$sSo4NodeV4mainE3sumys5Int32Vs4SpanVys4CellVyAFGGFZ"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo4NodeV4mainE3sumys5Int32Vs4SpanVys4CellVyAFGGFZ"(ptr %0, i{{32|64}} %1)
  @cxx @implementation
  public static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

// Instance methods. The peer of a const method of a trivial class passes a
// copy of the object on as `self`. The peer of a method that is not const
// passes the object itself.

extension Stats {
  // int Stats::sumMethod(const int *p, int n) const;
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK5Stats9sumMethodEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?sumMethod@Stats@@QEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$sSo5StatsV4mainE9sumMethodys5Int32Vs4SpanVys4CellVyAFGGF"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5StatsV4mainE9sumMethodys5Int32Vs4SpanVys4CellVyAFGGF"(ptr %0, i{{32|64}} %1, i32 %2)
  @unsafe @cxx @implementation
  public func sumMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // void Stats::fillMethod(int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}void @_ZN5Stats10fillMethodEPii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}void @"?fillMethod@Stats@@QEAAXPEAHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc void @"$sSo5StatsV4mainE10fillMethodyys4SpanVys11MutableCellVys5Int32VGGF"({{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK: define {{.*}}swiftcc void @"$sSo5StatsV4mainE10fillMethodyys4SpanVys11MutableCellVys5Int32VGGF"(
  @unsafe @cxx @implementation
  public mutating func fillMethod(_ p: Span<MutableCell<CInt>>) {}
}

// A const and a non-const overload.

extension Stats {
  // int Stats::both(const int *p, int n) const;
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK5Stats4bothEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?both@Stats@@QEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$sSo5StatsV4mainE4bothys5Int32Vs4SpanVys4CellVyAFGGF"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5StatsV4mainE4bothys5Int32Vs4SpanVys4CellVyAFGGF"(
  @unsafe @cxx @implementation
  public func both(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // int Stats::both(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Stats4bothEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?both@Stats@@QEAAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$sSo5StatsV4mainE11bothInPlaceys5Int32Vs4SpanVys4CellVyAFGGF"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5StatsV4mainE11bothInPlaceys5Int32Vs4SpanVys4CellVyAFGGF"(
  @unsafe @cxx(both) @implementation
  public mutating func bothInPlace(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

// For a class that is not trivially copyable the peer of a const method
// passes the object itself on as `self`, without a copy.

extension Tracked {
  // int Tracked::sumMethod(const int *p, int n) const;
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK7Tracked9sumMethodEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?sumMethod@Tracked@@QEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK-NOT: {{_ZN7TrackedC|[?][?]0Tracked@@}}
  // CHECK: call swiftcc i32 @"$sSo7TrackedV4mainE9sumMethodys5Int32Vs4SpanVys4CellVyAFGGF"({{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK: define {{.*}}swiftcc i32 @"$sSo7TrackedV4mainE9sumMethodys5Int32Vs4SpanVys4CellVyAFGGF"(
  @unsafe @cxx @implementation
  public func sumMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A Swift caller reaches the static method directly, not through C++.

// CHECK-LABEL: define {{.*}}swiftcc i32 @"$s4main7callSumys5Int32Vs4SpanVys4CellVyADGGF"(
// CHECK: call swiftcc i32 @"$sSo5StatsV4mainE3sumys5Int32Vs4SpanVys4CellVyAFGGFZ"(
// CHECK-NOT: {{Stats3sumEPKii|[?]sum@Stats@@}}
// CHECK: ret i32
public func callSum(_ span: Span<Cell<CInt>>) -> CInt {
  return Stats.sum(span)
}

// And so for a method.

// CHECK-LABEL: define {{.*}}swiftcc i32 @"$s4main13callSumMethodys5Int32VSo5StatsV_s4SpanVys4CellVyADGGtF"(
// CHECK: call swiftcc i32 @"$sSo5StatsV4mainE9sumMethodys5Int32Vs4SpanVys4CellVyAFGGF"(
// CHECK-NOT: {{Stats9sumMethodEPKii|[?]sumMethod@Stats@@}}
// CHECK: ret i32
public func callSumMethod(_ stats: Stats, _ span: Span<Cell<CInt>>) -> CInt {
  return unsafe stats.sumMethod(span)
}
