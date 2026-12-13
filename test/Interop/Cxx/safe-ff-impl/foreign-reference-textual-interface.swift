// A textual interface declares a safe `@cxx @implementation` method of a C++
// foreign reference type as an ordinary Swift method of the class, which a
// client calls with the convention the module defines it with, also through
// a subclass.

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/iface)
// RUN: %target-swift-frontend -typecheck \
// RUN:   -swift-version 5 \
// RUN:   -parse-as-library \
// RUN:   -emit-module-interface-path %t/iface/SafeFFImplForeignReferenceInterface.swiftinterface \
// RUN:   %s \
// RUN:   -module-name SafeFFImplForeignReferenceInterface \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs
// RUN: %FileCheck %s \
// RUN:   --input-file %t/iface/SafeFFImplForeignReferenceInterface.swiftinterface \
// RUN:   --implicit-check-not=@cxx \
// RUN:   --implicit-check-not=@implementation \
// RUN:   --implicit-check-not='{{Unsafe(Mutable)?Pointer}}'

// RUN: %target-swift-emit-ir \
// RUN:   -module-name SafeFFImplForeignReferenceInterface \
// RUN:   -parse-as-library \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s --check-prefix=IMPL
// RUN: %target-swift-emit-silgen \
// RUN:   -module-name SafeFFImplForeignReferenceInterfaceClient \
// RUN:   -parse-as-library \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs -I %t/iface \
// RUN:   -module-cache-path %t/module-cache \
// RUN:   %S/Inputs/foreign-reference-textual-interface-client.swift \
// RUN:   | %FileCheck %s --check-prefix=CLIENT

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import ForeignReference

extension Counter {
  // int Counter::sum(const int *p, int n) const;
  // CHECK: {{^}}  public func sum(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>) -> Swift{{::|\.}}CInt{{$}}
  // IMPL: define {{.*}}swiftcc i32 @"$sSo7CounterV35SafeFFImplForeignReferenceInterfaceE3sumys5Int32Vs4SpanVys4CellVyAFGGF"(ptr %0, i{{32|64}} %1, ptr {{.*}}swiftself {{.*}}%2)
  // CLIENT-DAG: function_ref @$sSo7CounterV35SafeFFImplForeignReferenceInterfaceE3sumys5Int32Vs4SpanVys4CellVyAFGGF : $@convention(method) (@guaranteed Span<Cell<Int32>>, Counter) -> Int32
  @cxx @implementation
  public func sum(_ p: Span<Cell<CInt>>) -> CInt {
    return value + CInt(p.count)
  }

  // Counter *Counter::retained(const int *p, int n);
  // CHECK: {{^}}  public func retained(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>) -> ForeignReference{{::|\.}}Counter{{$}}
  // IMPL: define {{.*}}swiftcc ptr @"$sSo7CounterV35SafeFFImplForeignReferenceInterfaceE8retainedyABs4SpanVys4CellVys5Int32VGGF"(
  // CLIENT-DAG: function_ref @$sSo7CounterV35SafeFFImplForeignReferenceInterfaceE8retainedyABs4SpanVys4CellVys5Int32VGGF : $@convention(method) (@guaranteed Span<Cell<Int32>>, Counter) -> @owned Counter
  @cxx @implementation
  public func retained(_ p: Span<Cell<CInt>>) -> Counter {
    return self
  }
}

extension Base {
  // int Base::inherited(const int *p, int n) const;
  // CHECK: {{^}}  public func inherited(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>) -> Swift{{::|\.}}CInt{{$}}
  // IMPL: define {{.*}}swiftcc i32 @"$sSo4BaseV35SafeFFImplForeignReferenceInterfaceE9inheritedys5Int32Vs4SpanVys4CellVyAFGGF"(
  // CLIENT-DAG: function_ref @$sSo4BaseV35SafeFFImplForeignReferenceInterfaceE9inheritedys5Int32Vs4SpanVys4CellVyAFGGF : $@convention(method) (@guaranteed Span<Cell<Int32>>, Base) -> Int32
  @cxx @implementation
  public func inherited(_ p: Span<Cell<CInt>>) -> CInt {
    return value + CInt(p.count)
  }
}
