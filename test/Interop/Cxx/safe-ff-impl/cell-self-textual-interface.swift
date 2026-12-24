// A textual interface declares a safe `@cxx @implementation` method of a
// `Ref` of a cell as an ordinary Swift method of that `Ref`, which a client
// calls with the convention the module defines it with.

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/iface)
// RUN: %target-swift-frontend -typecheck \
// RUN:   -swift-version 5 \
// RUN:   -parse-as-library \
// RUN:   -emit-module-interface-path %t/iface/SafeFFImplCellSelfInterface.swiftinterface \
// RUN:   %s \
// RUN:   -module-name SafeFFImplCellSelfInterface \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs
// RUN: %FileCheck %s \
// RUN:   --input-file %t/iface/SafeFFImplCellSelfInterface.swiftinterface \
// RUN:   --implicit-check-not=@cxx \
// RUN:   --implicit-check-not=@implementation \
// RUN:   --implicit-check-not='func measure' \
// RUN:   --implicit-check-not='func which' \
// RUN:   --implicit-check-not=Shape \
// RUN:   --implicit-check-not='{{Unsafe(Mutable)?Pointer}}'

// RUN: %target-swift-emit-ir \
// RUN:   -module-name SafeFFImplCellSelfInterface \
// RUN:   -parse-as-library \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s --check-prefix=IMPL
// RUN: %target-swift-emit-silgen \
// RUN:   -module-name SafeFFImplCellSelfInterfaceClient \
// RUN:   -parse-as-library \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs -I %t/iface \
// RUN:   -module-cache-path %t/module-cache \
// RUN:   %S/Inputs/cell-self-textual-interface-client.swift \
// RUN:   | %FileCheck %s --check-prefix=CLIENT

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import CellSelf

// CHECK: extension Swift{{::|\.}}Ref where Value == Swift{{::|\.}}Cell<CellSelf{{::|\.}}Counter> {
extension Ref<Cell<Counter>> {
  // int Counter::sum(const int *p, int n) const;
  // CHECK: {{^}}  public func sum(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>) -> Swift{{::|\.}}CInt{{$}}
  // IMPL: define {{.*}}swiftcc i32 @"$ss3RefV27SafeFFImplCellSelfInterfaces0D0VySo7CounterVGRszlE3sumys5Int32Vs4SpanVyAEyAKGGF"(ptr %0, i{{32|64}} %1, ptr %2)
  // CLIENT-DAG: function_ref @$ss3RefV27SafeFFImplCellSelfInterfaces0D0VySo7CounterVGRszlE3sumys5Int32Vs4SpanVyAEyAKGGF : $@convention(method) (@guaranteed Span<Cell<Int32>>, @guaranteed Ref<Cell<Counter>>) -> Int32
  @cxx @implementation
  public func sum(_ p: Span<Cell<CInt>>) -> CInt {
    return value.value.count + CInt(p.count)
  }

  // int Counter::weighted(const int *p, int n, int weight) const;
  // CHECK: {{^}}  public func scale(values p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>, by weight: Swift{{::|\.}}CInt) -> Swift{{::|\.}}CInt{{$}}
  // IMPL: define {{.*}}swiftcc i32 @"$ss3RefV27SafeFFImplCellSelfInterfaces0D0VySo7CounterVGRszlE5scale6values2bys5Int32Vs4SpanVyAEyAMGG_AMtF"(
  // CLIENT-DAG: function_ref @$ss3RefV27SafeFFImplCellSelfInterfaces0D0VySo7CounterVGRszlE5scale6values2bys5Int32Vs4SpanVyAEyAMGG_AMtF : $@convention(method) (@guaranteed Span<Cell<Int32>>, Int32, @guaranteed Ref<Cell<Counter>>) -> Int32
  @cxx(weighted) @implementation
  public func scale(values p: Span<Cell<CInt>>, by weight: CInt) -> CInt {
    return value.value.count * weight
  }

  // An ordinary implementation and an internal one are not declared.

  // int Counter::measure(int x) const;
  @cxx @implementation
  public func measure(_ x: CInt) -> CInt { x }

  // int Counter::which(const int *p, int n) const;
  @cxx @implementation
  func which(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

// CHECK: extension Swift{{::|\.}}Ref where Value == Swift{{::|\.}}MutableCell<CellSelf{{::|\.}}Counter> {
extension Ref<MutableCell<Counter>> {
  // void Counter::fill(int *p, int n);
  // CHECK: {{^}}  public func fill(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}MutableCell<Swift{{::|\.}}CInt>>){{$}}
  // IMPL: define {{.*}}swiftcc void @"$ss3RefV27SafeFFImplCellSelfInterfaces07MutableD0VySo7CounterVGRszlE4fillyys4SpanVyAEys5Int32VGGF"(
  // CLIENT-DAG: function_ref @$ss3RefV27SafeFFImplCellSelfInterfaces07MutableD0VySo7CounterVGRszlE4fillyys4SpanVyAEys5Int32VGGF : $@convention(method) (@guaranteed Span<MutableCell<Int32>>, @guaranteed Ref<MutableCell<Counter>>) -> ()
  @cxx @implementation
  public func fill(_ p: Span<MutableCell<CInt>>) {
    for i in p.indices { p[i].value = value.value.count }
  }
}

// The implementation of a virtual method is not declared.

extension Ref<Cell<Shape>> {
  // virtual int Shape::area(const int *p, int n) const;
  @cxx @implementation
  public func area(_ p: Span<Cell<CInt>>) -> CInt { value.value.sides }
}
