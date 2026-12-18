// A textual interface leaves out a safe `@cxx @implementation` function that
// implements a virtual C++ method, which clients cannot call: they call the
// imported method, which is dispatched. The implementation of a method that
// is not virtual is declared.

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/iface)
// RUN: %target-swift-frontend -typecheck \
// RUN:   -swift-version 5 \
// RUN:   -parse-as-library \
// RUN:   -emit-module-interface-path %t/iface/SafeFFImplVirtualInterface.swiftinterface \
// RUN:   %s \
// RUN:   -module-name SafeFFImplVirtualInterface \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs
// RUN: %FileCheck %s \
// RUN:   --input-file %t/iface/SafeFFImplVirtualInterface.swiftinterface \
// RUN:   --implicit-check-not=@cxx \
// RUN:   --implicit-check-not=@implementation \
// RUN:   --implicit-check-not='func area' \
// RUN:   --implicit-check-not='func fillImpl' \
// RUN:   --implicit-check-not='func sound'

// RUN: %target-swift-emit-silgen \
// RUN:   -module-name SafeFFImplVirtualInterfaceClient \
// RUN:   -parse-as-library \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs -I %t/iface \
// RUN:   -module-cache-path %t/module-cache \
// RUN:   %S/Inputs/virtual-textual-interface-client.swift \
// RUN:   | %FileCheck %s --check-prefix=CLIENT

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Virtual

// CHECK: extension Virtual{{::|\.}}Shape {
extension Shape {
  // virtual int Shape::area(const int *p, int n) const;
  // CLIENT-LABEL: sil hidden [ossa] @$s32SafeFFImplVirtualInterfaceClient011areaThroughD0
  // CLIENT: function_ref @$sSo5ShapeV4areays5Int32VSPyAEG_AEtFTo : $@convention(cxx_method) (UnsafePointer<Int32>, Int32, Shape) -> Int32
  // CLIENT: sil {{.*}}[asmname "{{.*}}__synthesizedVirtualCall_area{{.*}}"] [clang Shape.area] @$sSo5ShapeV4areays5Int32VSPyAEG_AEtFTo
  @cxx @implementation
  public func area(_ p: Span<Cell<CInt>>) -> CInt {
    return sides + CInt(p.count)
  }

  // virtual void Shape::fill(int *p, int n);
  @cxx(fill) @implementation
  public func fillImpl(_ p: Span<MutableCell<CInt>>) {}

  // int Shape::plain(const int *p, int n) const;
  // CHECK-NEXT: {{^}}  public func plain(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>) -> Swift{{::|\.}}CInt{{$}}
  // CHECK-NEXT: {{^}}}
  // CLIENT-LABEL: sil hidden [ossa] @$s32SafeFFImplVirtualInterfaceClient012plainThroughD0
  // CLIENT: function_ref @$sSo5ShapeV26SafeFFImplVirtualInterfaceE5plainys5Int32Vs4SpanVys4CellVyAFGGF : $@convention(method) (@guaranteed Span<Cell<Int32>>, Shape) -> Int32
  @cxx @implementation
  public func plain(_ p: Span<Cell<CInt>>) -> CInt {
    return CInt(p.count)
  }
}

extension Animal {
  // virtual int Animal::sound(const int *p, int n) const;
  @unsafe @cxx @implementation
  public func sound(_ p: Span<Cell<CInt>>) -> CInt {
    return legs + CInt(p.count)
  }
}
