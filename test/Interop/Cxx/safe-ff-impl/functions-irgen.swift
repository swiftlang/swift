// A safe `@cxx @implementation` function has a Swift symbol. Its generated
// peer defines the C++ function and calls it. No macro plugin is needed.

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

import Functions


// int sumSpan(const int *p, int n);
// CHECK: define {{.*}}swiftcc i32 @"$s4main7sumSpanys5Int32Vs0C0Vys4CellVyADGGF"(ptr %0, i{{32|64}} %1)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z7sumSpanPKii(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?sumSpan@@YAHPEBHH@Z"(ptr %0, i32 %1)
// CHECK: call swiftcc i32 @"$s4main7sumSpanys5Int32Vs0C0Vys4CellVyADGGF"(
@cxx @implementation
public func sumSpan(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// void fillSpan(int *p, int n, int value);
// CHECK: define {{.*}}swiftcc void @"$s4main8fillSpanyys0C0Vys11MutableCellVys5Int32VGG_AHtF"(
// CHECK-SYSV-LABEL: define {{.*}}void @_Z8fillSpanPiii(ptr %0, i32 %1, i32 %2)
// CHECK-WIN-LABEL: define {{.*}}void @"?fillSpan@@YAXPEAHHH@Z"(ptr %0, i32 %1, i32 %2)
// CHECK: call swiftcc void @"$s4main8fillSpanyys0C0Vys11MutableCellVys5Int32VGG_AHtF"(
@cxx @implementation
public func fillSpan(_ p: Span<MutableCell<CInt>>, _ value: CInt) {}

// A pointer that may escape is a buffer pointer for the implementation.

// const int *findAny(const int *p, int n, const int *values, int m);
// CHECK: define {{.*}}swiftcc ptr @"$s4main7findAnyySPys5Int32VGSgSRyADG_s4SpanVys4CellVyADGGtF"(ptr %0, i{{32|64}} %1, ptr %2, i{{32|64}} %3)
// CHECK-SYSV-LABEL: define {{.*}}ptr @_Z7findAnyPKiiS0_i(ptr %0, i32 %1, ptr %2, i32 %3)
// CHECK-WIN-LABEL: define {{.*}}ptr @"?findAny@@YAPEBHPEBHH0H@Z"(ptr %0, i32 %1, ptr %2, i32 %3)
@cxx @implementation
public func findAny(
  _ p: UnsafeBufferPointer<CInt>, _ values: Span<Cell<CInt>>
) -> UnsafePointer<CInt>? { nil }

// int sumOrNull(const int *p, int n);
// CHECK: define {{.*}}swiftcc i32 @"$s4main9sumOrNullys5Int32Vs4SpanVys4CellVyADGGSgF"(
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z9sumOrNullPKii(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?sumOrNull@@YAHPEBHH@Z"(ptr %0, i32 %1)
@cxx @implementation
public func sumOrNull(_ p: Span<Cell<CInt>>?) -> CInt { 0 }

// A parameter used in a count expression is a parameter of both.

// int sumScaled(const int *p, int n, int scale);
// CHECK: define {{.*}}swiftcc i32 @"$s4main9sumScaledys5Int32Vs4SpanVys4CellVyADGG_A2DtF"(ptr %0, i{{32|64}} %1, i32 %2, i32 %3)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z9sumScaledPKiii(ptr %0, i32 %1, i32 %2)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?sumScaled@@YAHPEBHHH@Z"(ptr %0, i32 %1, i32 %2)
@cxx @implementation
public func sumScaled(
  _ p: Span<Cell<CInt>>, _ n: CInt, _ scale: CInt
) -> CInt { 0 }


// The Swift symbol has the Swift name, the C++ one the C++ name.

// int sumRenamed(const int *p, int n);
// CHECK: define {{.*}}swiftcc i32 @"$s4main14sumRenamedImplys5Int32Vs4SpanVys4CellVyADGGF"(
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z10sumRenamedPKii(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?sumRenamed@@YAHPEBHH@Z"(ptr %0, i32 %1)
// CHECK: call swiftcc i32 @"$s4main14sumRenamedImplys5Int32Vs4SpanVys4CellVyADGGF"(
@cxx(sumRenamed) @implementation
public func sumRenamedImpl(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// int sumLabeled(const int *p, int n, int scale);
// CHECK: define {{.*}}swiftcc i32 @"$s4main10sumLabeled6values5scales5Int32Vs4SpanVys4CellVyAFGG_AFtF"(
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z10sumLabeledPKiii(ptr %0, i32 %1, i32 %2)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?sumLabeled@@YAHPEBHHH@Z"(ptr %0, i32 %1, i32 %2)
@cxx @implementation
public func sumLabeled(
  values p: Span<Cell<CInt>>, scale: CInt
) -> CInt { 0 }

// extern "C" int sumExternC(const int *p, int n);
// CHECK: define {{.*}}swiftcc i32 @"$s4main10sumExternCys5Int32Vs4SpanVys4CellVyADGGF"(
// CHECK-LABEL: define {{.*}}i32 @sumExternC(ptr %0, i32 %1)
@cxx @implementation
public func sumExternC(_ p: Span<Cell<CInt>>) -> CInt { 0 }


// Both symbols have the linkage of the function's access level.

// int sumInternal(const int *p, int n);
// CHECK: define {{(hidden )?}}swiftcc i32 @"$s4main11sumInternalys5Int32Vs4SpanVys4CellVyADGGF"(
// CHECK-SYSV-LABEL: define {{(hidden )?}}i32 @_Z11sumInternalPKii(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define {{(hidden )?}}i32 @"?sumInternal@@YAHPEBHH@Z"(ptr %0, i32 %1)
@cxx @implementation
func sumInternal(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// int sumPrivate(const int *p, int n);
// CHECK: define internal swiftcc i32 @"$s4main10sumPrivate{{.*}}F"(
// CHECK-SYSV-LABEL: define internal i32 @_Z10sumPrivatePKii(ptr %0, i32 %1)
// CHECK-WIN-LABEL: define internal i32 @"?sumPrivate@@YAHPEBHH@Z"(ptr %0, i32 %1)
@cxx @implementation
private func sumPrivate(_ p: Span<Cell<CInt>>) -> CInt { 0 }


// A Swift caller reaches the function directly, not through C++.

// CHECK-LABEL: define {{.*}}swiftcc i32 @"$s4main11callSumSpanys5Int32Vs0D0Vys4CellVyADGGF"(
// CHECK: call swiftcc i32 @"$s4main7sumSpanys5Int32Vs0C0Vys4CellVyADGGF"(
// CHECK-NOT: {{sumSpanPKii|[?]sumSpan@@}}
// CHECK: ret i32
public func callSumSpan(_ cells: Span<Cell<CInt>>) -> CInt {
  return sumSpan(cells)
}
