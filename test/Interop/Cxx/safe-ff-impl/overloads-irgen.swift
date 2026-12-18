// The generated peer of a safe `@cxx @implementation` function defines the
// overload it was selected for and calls that function.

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

import Overloads


// int total(const int *p, int n);
// CHECK: define {{.*}}swiftcc i32 @"$s4main5totalys5Int32Vs4SpanVys4CellVyADGGF"(ptr %0, i{{32|64}} %1)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z5totalPKii(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?total@@YAHPEBHH@Z"(ptr %0, i32 %1)
// CHECK: call swiftcc i32 @"$s4main5totalys5Int32Vs4SpanVys4CellVyADGGF"(
@cxx @implementation
public func total(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// long long total(const long long *p, int n);
// CHECK: define {{.*}}swiftcc i64 @"$s4main5totalys5Int64Vs4SpanVys4CellVyADGGF"(ptr %0, i{{32|64}} %1)
// CHECK-SYSV-LABEL: define {{.*}}i64 @_Z5totalPKxi(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define {{.*}}i64 @"?total@@YA_JPEB_JH@Z"(ptr %0, i32 %1)
// CHECK: call swiftcc i64 @"$s4main5totalys5Int64Vs4SpanVys4CellVyADGGF"(
@cxx @implementation
public func total(_ p: Span<Cell<CLongLong>>) -> CLongLong { 0 }

// int total(const int *p, int n, int scale);
// CHECK: define {{.*}}swiftcc i32 @"$s4main5totalys5Int32Vs4SpanVys4CellVyADGG_ADtF"(ptr %0, i{{32|64}} %1, i32 %2)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z5totalPKiii(ptr %0, i32 %1, i32 %2)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?total@@YAHPEBHHH@Z"(ptr %0, i32 %1, i32 %2)
// CHECK: call swiftcc i32 @"$s4main5totalys5Int32Vs4SpanVys4CellVyADGG_ADtF"(
@cxx @implementation
public func total(_ p: Span<Cell<CInt>>, _ scale: CInt) -> CInt { 0 }

// An ordinary implementation of another overload.

// int total(int x);
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z5totali(i32 %0)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?total@@YAHH@Z"(i32 %0)
@cxx @implementation
public func total(_ x: CInt) -> CInt { 0 }

// int touch(const int *p, int n);
// CHECK: define {{.*}}swiftcc i32 @"$s4main5touchys5Int32Vs4SpanVys4CellVyADGGF"(ptr %0, i{{32|64}} %1)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z5touchPKii(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?touch@@YAHPEBHH@Z"(ptr %0, i32 %1)
// CHECK: call swiftcc i32 @"$s4main5touchys5Int32Vs4SpanVys4CellVyADGGF"(
@cxx @implementation
public func touch(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// int touch(int *p, int n);
// CHECK: define {{.*}}swiftcc i32 @"$s4main5touchys5Int32Vs4SpanVys11MutableCellVyADGGF"(ptr %0, i{{32|64}} %1)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z5touchPii(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?touch@@YAHPEAHH@Z"(ptr %0, i32 %1)
// CHECK: call swiftcc i32 @"$s4main5touchys5Int32Vs4SpanVys11MutableCellVyADGGF"(
@cxx @implementation
public func touch(_ p: Span<MutableCell<CInt>>) -> CInt { 0 }

// Implemented under other Swift names.

// int count(const int *p, int n);
// CHECK: define {{.*}}swiftcc i32 @"$s4main9countInts2ins5Int32Vs4SpanVys4CellVyAEGG_tF"(ptr %0, i{{32|64}} %1)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z5countPKii(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?count@@YAHPEBHH@Z"(ptr %0, i32 %1)
// CHECK: call swiftcc i32 @"$s4main9countInts2ins5Int32Vs4SpanVys4CellVyAEGG_tF"(
@cxx(count) @implementation
public func countInts(in p: Span<Cell<CInt>>) -> CInt { 0 }

// int count(const long long *p, int n);
// CHECK: define {{.*}}swiftcc i32 @"$s4main10countLongs2ins5Int32Vs4SpanVys4CellVys5Int64VGG_tF"(ptr %0, i{{32|64}} %1)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z5countPKxi(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?count@@YAHPEB_JH@Z"(ptr %0, i32 %1)
// CHECK: call swiftcc i32 @"$s4main10countLongs2ins5Int32Vs4SpanVys4CellVys5Int64VGG_tF"(
@cxx(count) @implementation
public func countLongs(in p: Span<Cell<CLongLong>>) -> CInt { 0 }

// Overloads by a C++ reference.

// int byReference(const int *p, int n, Widget &w);
// CHECK: define {{.*}}swiftcc i32 @"$s4main11byReferenceys5Int32Vs4SpanVys4CellVyADGG_So6WidgetVztF"(ptr %0, i{{32|64}} %1, ptr {{.*}}%2)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z11byReferencePKiiR6Widget(ptr %0, i32 %1, ptr %2)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?byReference@@YAHPEBHHAEAUWidget@@@Z"(ptr %0, i32 %1, ptr %2)
// CHECK: call swiftcc i32 @"$s4main11byReferenceys5Int32Vs4SpanVys4CellVyADGG_So6WidgetVztF"(
@unsafe @cxx @implementation
public func byReference(_ p: Span<Cell<CInt>>, _ w: inout Widget) -> CInt { 0 }

// int byReference(const int *p, int n, const Widget &w);
// CHECK: define {{.*}}swiftcc i32 @"$s4main16byConstReferenceys5Int32Vs4SpanVys4CellVyADGG_So6WidgetVtF"(ptr %0, i{{32|64}} %1, i32 %2)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z11byReferencePKiiRK6Widget(ptr %0, i32 %1, ptr %2)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?byReference@@YAHPEBHHAEBUWidget@@@Z"(ptr %0, i32 %1, ptr %2)
// CHECK: call swiftcc i32 @"$s4main16byConstReferenceys5Int32Vs4SpanVys4CellVyADGG_So6WidgetVtF"(
@unsafe @cxx(byReference) @implementation
public func byConstReference(
  _ p: Span<Cell<CInt>>, _ w: borrowing Widget
) -> CInt { 0 }
