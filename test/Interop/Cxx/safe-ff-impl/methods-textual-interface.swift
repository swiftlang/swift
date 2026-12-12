// A textual interface declares a safe `@cxx @implementation` method as an
// ordinary Swift method of the C++ class, which a client calls with the
// convention the module defines it with.

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/iface)
// RUN: %target-swift-frontend -typecheck \
// RUN:   -swift-version 5 \
// RUN:   -parse-as-library \
// RUN:   -emit-module-interface-path %t/iface/SafeFFImplMethodsInterface.swiftinterface \
// RUN:   %s \
// RUN:   -module-name SafeFFImplMethodsInterface \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs
// RUN: %FileCheck %s \
// RUN:   --input-file %t/iface/SafeFFImplMethodsInterface.swiftinterface \
// RUN:   --implicit-check-not=@cxx \
// RUN:   --implicit-check-not=@implementation \
// RUN:   --implicit-check-not=_addressableSelf \
// RUN:   --implicit-check-not='{{Unsafe(Mutable)?Pointer}}'

// RUN: %target-swift-emit-ir \
// RUN:   -module-name SafeFFImplMethodsInterface \
// RUN:   -parse-as-library \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s --check-prefix=IMPL
// RUN: %target-swift-emit-silgen \
// RUN:   -module-name SafeFFImplMethodsInterfaceClient \
// RUN:   -parse-as-library \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs -I %t/iface \
// RUN:   -module-cache-path %t/module-cache \
// RUN:   %S/Inputs/methods-textual-interface-client.swift \
// RUN:   | %FileCheck %s --check-prefix=CLIENT

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Methods

extension Stats {
  // int Stats::sumMethod(const int *p, int n) const;
  // CHECK: {{^}}  @unsafe public func sumMethod(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>) -> Swift{{::|\.}}CInt{{$}}
  // IMPL: define {{.*}}swiftcc i32 @"$sSo5StatsV26SafeFFImplMethodsInterfaceE9sumMethodys5Int32Vs4SpanVys4CellVyAFGGF"(ptr %0, i{{32|64}} %1, i32 %2)
  // CLIENT-DAG: function_ref @$sSo5StatsV26SafeFFImplMethodsInterfaceE9sumMethodys5Int32Vs4SpanVys4CellVyAFGGF : $@convention(method) (@guaranteed Span<Cell<Int32>>, Stats) -> Int32
  @unsafe @cxx @implementation
  public func sumMethod(_ p: Span<Cell<CInt>>) -> CInt {
    return bias + CInt(p.count)
  }

  // void Stats::fillMethod(int *p, int n);
  // CHECK: {{^}}  @unsafe public mutating func fillMethod(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}MutableCell<Swift{{::|\.}}CInt>>){{$}}
  // IMPL: define {{.*}}swiftcc void @"$sSo5StatsV26SafeFFImplMethodsInterfaceE10fillMethodyys4SpanVys11MutableCellVys5Int32VGGF"(
  // CLIENT-DAG: function_ref @$sSo5StatsV26SafeFFImplMethodsInterfaceE10fillMethodyys4SpanVys11MutableCellVys5Int32VGGF : $@convention(method) (@guaranteed Span<MutableCell<Int32>>, @inout Stats) -> ()
  @unsafe @cxx @implementation
  public mutating func fillMethod(_ p: Span<MutableCell<CInt>>) {
    for i in p.indices { p[i].value = bias }
  }
}
