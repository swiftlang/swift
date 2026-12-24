// A textual interface declares a safe `@cxx @implementation` function as an
// ordinary Swift function, without `@cxx` and `@implementation`.

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/iface)
// RUN: %target-swift-emit-module-interface(%t/iface/SafeFFImplInterface.swiftinterface) \
// RUN:   %s \
// RUN:   -module-name SafeFFImplInterface \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs
// RUN: %FileCheck %s \
// RUN:   --input-file %t/iface/SafeFFImplInterface.swiftinterface \
// RUN:   --implicit-check-not=@cxx \
// RUN:   --implicit-check-not=@implementation \
// RUN:   --implicit-check-not='{{Unsafe(Mutable)?Pointer}}' \
// RUN:   --implicit-check-not=sumInternal \
// RUN:   --implicit-check-not=sumFromSwift

// The interface compiles.
// RUN: %target-swift-typecheck-module-from-interface(%t/iface/SafeFFImplInterface.swiftinterface) \
// RUN:   -module-name SafeFFImplInterface \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs

// A client of the interface calls the Swift symbols the module defines.
// RUN: %target-swift-emit-ir \
// RUN:   -module-name SafeFFImplInterface \
// RUN:   -parse-as-library \
// RUN:   -enable-library-evolution \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s --check-prefix=IMPL
// RUN: %target-swift-emit-silgen \
// RUN:   -module-name SafeFFImplInterfaceClient \
// RUN:   -parse-as-library \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs -I %t/iface \
// RUN:   -module-cache-path %t/module-cache \
// RUN:   %S/Inputs/functions-textual-interface-client.swift \
// RUN:   | %FileCheck %s --check-prefix=CLIENT \
// RUN:     --implicit-check-not='convention(c)'

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Functions

// int sumSpan(const int *p, int n);
// CHECK: {{^}}public func sumSpan(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>) -> Swift{{::|\.}}CInt{{$}}
// IMPL: define {{.*}}swiftcc i32 @"$s19SafeFFImplInterface7sumSpanys5Int32Vs0E0Vys4CellVyADGGF"(
// CLIENT-DAG: function_ref @$s19SafeFFImplInterface7sumSpanys5Int32Vs0E0Vys4CellVyADGGF : $@convention(thin)
@cxx @implementation
public func sumSpan(_ p: Span<Cell<CInt>>) -> CInt {
  var sum: CInt = 0
  for i in p.indices { sum += p[i].value }
  return sum
}

// void fillSpan(int *p, int n, int value);
// CHECK: {{^}}public func fillSpan(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}MutableCell<Swift{{::|\.}}CInt>>, _ value: Swift{{::|\.}}CInt){{$}}
// IMPL: define {{.*}}swiftcc void @"$s19SafeFFImplInterface8fillSpanyys0E0Vys11MutableCellVys5Int32VGG_AHtF"(
// CLIENT-DAG: function_ref @$s19SafeFFImplInterface8fillSpanyys0E0Vys11MutableCellVys5Int32VGG_AHtF : $@convention(thin)
@cxx @implementation
public func fillSpan(_ p: Span<MutableCell<CInt>>, _ value: CInt) {
  for i in p.indices { p[i].value = value }
}

// The interface declares the Swift name, not the C++ one.

// int sumRenamed(const int *p, int n);
// CHECK: {{^}}public func sumRenamedImpl(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>) -> Swift{{::|\.}}CInt{{$}}
// IMPL: define {{.*}}swiftcc i32 @"$s19SafeFFImplInterface14sumRenamedImplys5Int32Vs4SpanVys4CellVyADGGF"(
// CLIENT-DAG: function_ref @$s19SafeFFImplInterface14sumRenamedImplys5Int32Vs4SpanVys4CellVyADGGF : $@convention(thin)
@cxx(sumRenamed) @implementation
public func sumRenamedImpl(_ p: Span<Cell<CInt>>) -> CInt {
  return sumSpan(p)
}

// int sumLabeled(const int *p, int n, int scale);
// CHECK: {{^}}public func sumLabeled(values p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>, scale: Swift{{::|\.}}CInt) -> Swift{{::|\.}}CInt{{$}}
// IMPL: define {{.*}}swiftcc i32 @"$s19SafeFFImplInterface10sumLabeled6values5scales5Int32Vs4SpanVys4CellVyAFGG_AFtF"(
// CLIENT-DAG: function_ref @$s19SafeFFImplInterface10sumLabeled6values5scales5Int32Vs4SpanVys4CellVyAFGG_AFtF : $@convention(thin)
@cxx @implementation
public func sumLabeled(values p: Span<Cell<CInt>>, scale: CInt) -> CInt {
  return sumSpan(p) * scale
}

// int sumUnsafe(const int *p, int n);
// CHECK: {{^}}@unsafe public func sumUnsafe(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>) -> Swift{{::|\.}}CInt{{$}}
@unsafe @cxx @implementation
public func sumUnsafe(_ p: Span<Cell<CInt>>) -> CInt {
  return sumSpan(p)
}

// A `restrict` pointer is an `inout` span, and one that may escape a buffer
// pointer.

// void fillRestrict(int *restrict p, int n, int value);
// CHECK: {{^}}public func fillRestrict(_ p: inout Swift{{::|\.}}MutableSpan<Swift{{::|\.}}CInt>, _ value: Swift{{::|\.}}CInt){{$}}
// IMPL: define {{.*}}swiftcc void @"$s19SafeFFImplInterface12fillRestrictyys11MutableSpanVys5Int32VGz_AFtF"(
// CLIENT-DAG: function_ref @$s19SafeFFImplInterface12fillRestrictyys11MutableSpanVys5Int32VGz_AFtF : $@convention(thin)
@cxx @implementation
public func fillRestrict(_ p: inout MutableSpan<CInt>, _ value: CInt) {
  for i in p.indices { p[i] = value }
}

// int sumBuffer(const int *p, int n);
// CHECK: {{^}}public func sumBuffer(_ p: Swift{{::|\.}}UnsafeBufferPointer<Swift{{::|\.}}CInt>) -> Swift{{::|\.}}CInt{{$}}
// IMPL: define {{.*}}swiftcc i32 @"$s19SafeFFImplInterface9sumBufferys5Int32VSRyADGF"(
// CLIENT-DAG: function_ref @$s19SafeFFImplInterface9sumBufferys5Int32VSRyADGF : $@convention(thin)
@cxx @implementation
public func sumBuffer(_ p: UnsafeBufferPointer<CInt>) -> CInt {
  var sum: CInt = 0
  for i in p.indices { sum += unsafe p[i] }
  return sum
}

// An internal function and an ordinary implementation are not in it.

// int sumInternal(const int *p, int n);
@cxx @implementation
func sumInternal(_ p: Span<Cell<CInt>>) -> CInt {
  return sumSpan(p)
}

// int sumFromSwift(int count);
@cxx @implementation
public func sumFromSwift(_ count: CInt) -> CInt {
  return count
}
