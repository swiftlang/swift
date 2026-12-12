// A safe `@cxx @implementation` function in an extension of a C++ namespace
// is a static method with a Swift symbol; its generated peer defines the
// member of the namespace and calls it. No macro plugin is needed.

// RUN: %target-swift-emit-ir \
// RUN:   -module-name main \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s --check-prefixes=CHECK,CHECK-%target-abi

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Namespaces


extension Outer {
  // int Outer::sum(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Outer3sumEPKii(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?sum@Outer@@YAHPEBHH@Z"(ptr %0, i32 %1)
  // CHECK: call swiftcc i32 @"$sSo5OuterO4mainE3sumys5Int32Vs4SpanVys4CellVyAFGGFZ"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5OuterO4mainE3sumys5Int32Vs4SpanVys4CellVyAFGGFZ"(ptr %0, i{{32|64}} %1)
  @cxx @implementation
  public static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // void Outer::fill(int *p, int n, int value);
  // CHECK-SYSV-LABEL: define {{.*}}void @_ZN5Outer4fillEPiii(ptr %0, i32 %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}void @"?fill@Outer@@YAXPEAHHH@Z"(ptr %0, i32 %1, i32 %2)
  // CHECK: call swiftcc void @"$sSo5OuterO4mainE4fillyys4SpanVys11MutableCellVys5Int32VGG_AJtFZ"(
  // CHECK: define {{.*}}swiftcc void @"$sSo5OuterO4mainE4fillyys4SpanVys11MutableCellVys5Int32VGG_AJtFZ"(ptr %0, i{{32|64}} %1, i32 %2)
  @cxx @implementation
  public static func fill(_ p: Span<MutableCell<CInt>>, _ value: CInt) {}

  // Implemented under another Swift name.

  // int Outer::weighted(const int *p, int n, int weight);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Outer8weightedEPKiii(ptr %0, i32 %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?weighted@Outer@@YAHPEBHHH@Z"(ptr %0, i32 %1, i32 %2)
  // CHECK: call swiftcc i32 @"$sSo5OuterO4mainE5scale6values2bys5Int32Vs4SpanVys4CellVyAHGG_AHtFZ"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5OuterO4mainE5scale6values2bys5Int32Vs4SpanVys4CellVyAHGG_AHtFZ"(ptr %0, i{{32|64}} %1, i32 %2)
  @cxx(weighted) @implementation
  public static func scale(
    values p: Span<Cell<CInt>>, by weight: CInt
  ) -> CInt { 0 }
}

// Overloads, one of them implemented the ordinary way.

extension Outer {
  // int Outer::total(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Outer5totalEPKii(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?total@Outer@@YAHPEBHH@Z"(ptr %0, i32 %1)
  // CHECK: call swiftcc i32 @"$sSo5OuterO4mainE5totalys5Int32Vs4SpanVys4CellVyAFGGFZ"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5OuterO4mainE5totalys5Int32Vs4SpanVys4CellVyAFGGFZ"(ptr %0, i{{32|64}} %1)
  @cxx @implementation
  public static func total(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // long long Outer::total(const long long *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i64 @_ZN5Outer5totalEPKxi(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define {{.*}}i64 @"?total@Outer@@YA_JPEB_JH@Z"(ptr %0, i32 %1)
  // CHECK: call swiftcc i64 @"$sSo5OuterO4mainE5totalys5Int64Vs4SpanVys4CellVyAFGGFZ"(
  // CHECK: define {{.*}}swiftcc i64 @"$sSo5OuterO4mainE5totalys5Int64Vs4SpanVys4CellVyAFGGFZ"(ptr %0, i{{32|64}} %1)
  @cxx @implementation
  public static func total(_ p: Span<Cell<CLongLong>>) -> CLongLong { 0 }

  // int Outer::total(int x);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Outer5totalEi(i32 %0)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?total@Outer@@YAHH@Z"(i32 %0)
  @cxx @implementation
  public static func total(_ x: CInt) -> CInt { 0 }
}

// An inline namespace and a nested namespace.

extension Outer {
  // int Outer::v1::versioned(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Outer2v19versionedEPKii(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?versioned@v1@Outer@@YAHPEBHH@Z"(ptr %0, i32 %1)
  // CHECK: call swiftcc i32 @"$sSo5OuterO4mainE9versionedys5Int32Vs4SpanVys4CellVyAFGGFZ"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5OuterO4mainE9versionedys5Int32Vs4SpanVys4CellVyAFGGFZ"(ptr %0, i{{32|64}} %1)
  @cxx @implementation
  public static func versioned(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

extension Outer.Inner {
  // int Outer::Inner::sum(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN5Outer5Inner3sumEPKii(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?sum@Inner@Outer@@YAHPEBHH@Z"(ptr %0, i32 %1)
  // CHECK: call swiftcc i32 @"$sSo5OuterO5InnerO4mainE3sumys5Int32Vs4SpanVys4CellVyAHGGFZ"(
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5OuterO5InnerO4mainE3sumys5Int32Vs4SpanVys4CellVyAHGGFZ"(ptr %0, i{{32|64}} %1)
  @cxx @implementation
  public static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

// A function of the same name at the top level.

// int sum(const int *p, int n);
// CHECK: define {{.*}}swiftcc i32 @"$s4main3sumys5Int32Vs4SpanVys4CellVyADGGF"(ptr %0, i{{32|64}} %1)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z3sumPKii(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?sum@@YAHPEBHH@Z"(ptr %0, i32 %1)
// CHECK: call swiftcc i32 @"$s4main3sumys5Int32Vs4SpanVys4CellVyADGGF"(
@cxx @implementation
public func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
