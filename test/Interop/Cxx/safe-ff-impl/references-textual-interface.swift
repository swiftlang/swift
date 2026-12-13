// A textual interface declares a safe `@cxx @implementation` function that
// takes a C++ reference as an ordinary Swift function with a `borrowing` or an
// `inout` parameter, which a client calls with the convention the module
// defines it with.

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/iface)
// RUN: %target-swift-frontend -typecheck \
// RUN:   -swift-version 5 \
// RUN:   -parse-as-library \
// RUN:   -emit-module-interface-path %t/iface/SafeFFImplReferencesInterface.swiftinterface \
// RUN:   %s \
// RUN:   -module-name SafeFFImplReferencesInterface \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs
// RUN: %FileCheck %s \
// RUN:   --input-file %t/iface/SafeFFImplReferencesInterface.swiftinterface \
// RUN:   --implicit-check-not=@cxx \
// RUN:   --implicit-check-not=@implementation \
// RUN:   --implicit-check-not=AddressableParameters \
// RUN:   --implicit-check-not=_addressable \
// RUN:   --implicit-check-not='{{Unsafe(Mutable)?Pointer}}'

// RUN: %target-swift-emit-ir \
// RUN:   -module-name SafeFFImplReferencesInterface \
// RUN:   -parse-as-library \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s --check-prefix=IMPL
// RUN: %target-swift-emit-silgen \
// RUN:   -module-name SafeFFImplReferencesInterfaceClient \
// RUN:   -parse-as-library \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs -I %t/iface \
// RUN:   -module-cache-path %t/module-cache \
// RUN:   %S/Inputs/references-textual-interface-client.swift \
// RUN:   | %FileCheck %s --check-prefix=CLIENT

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import References

// A const reference to an object of a loadable type is a value.

// void fillFrom(int *p, int n, const int &value);
// CHECK: {{^}}@unsafe public func fillFrom(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}MutableCell<Swift{{::|\.}}CInt>>, _ value: borrowing Swift{{::|\.}}CInt){{$}}
// IMPL: define {{.*}}swiftcc void @"$s29SafeFFImplReferencesInterface8fillFromyys4SpanVys11MutableCellVys5Int32VGG_AHtF"(ptr %0, i{{32|64}} %1, i32 %2)
// CLIENT-DAG: function_ref @$s29SafeFFImplReferencesInterface8fillFromyys4SpanVys11MutableCellVys5Int32VGG_AHtF : $@convention(thin) (@guaranteed Span<MutableCell<Int32>>, Int32) -> ()
@unsafe @cxx @implementation
public func fillFrom(_ p: Span<MutableCell<CInt>>, _ value: borrowing CInt) {
  for i in p.indices { p[i].value = copy value }
}

// int sumWith(const int *p, int n, const Pair &pair);
// CHECK: {{^}}@unsafe public func sumWith(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>, _ pair: borrowing References{{::|\.}}Pair) -> Swift{{::|\.}}CInt{{$}}
// IMPL: define {{.*}}swiftcc i32 @"$s29SafeFFImplReferencesInterface7sumWithys5Int32Vs4SpanVys4CellVyADGG_So4PairVtF"(ptr %0, i{{32|64}} %1, i{{32|64}} %2
// CLIENT-DAG: function_ref @$s29SafeFFImplReferencesInterface7sumWithys5Int32Vs4SpanVys4CellVyADGG_So4PairVtF : $@convention(thin) (@guaranteed Span<Cell<Int32>>, Pair) -> Int32
@unsafe @cxx @implementation
public func sumWith(_ p: Span<Cell<CInt>>, _ pair: borrowing Pair) -> CInt {
  return CInt(p.count) + pair.first + pair.second
}

// A reference that is not const, and a const reference to an object of a
// class that is not trivially copyable, is the address.

// void countInto(const int *p, int n, int &counter);
// CHECK: {{^}}@unsafe public func countInto(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>, _ counter: inout Swift{{::|\.}}CInt){{$}}
// IMPL: define {{.*}}swiftcc void @"$s29SafeFFImplReferencesInterface9countIntoyys4SpanVys4CellVys5Int32VGG_AHztF"(ptr %0, i{{32|64}} %1, ptr {{.*}}%2)
// CLIENT-DAG: function_ref @$s29SafeFFImplReferencesInterface9countIntoyys4SpanVys4CellVys5Int32VGG_AHztF : $@convention(thin) (@guaranteed Span<Cell<Int32>>, @inout Int32) -> ()
@unsafe @cxx @implementation
public func countInto(_ p: Span<Cell<CInt>>, _ counter: inout CInt) {
  counter += CInt(p.count)
}

// int sumTracked(const int *p, int n, const Tracked &tracked);
// CHECK: {{^}}@unsafe public func sumTracked(_ p: Swift{{::|\.}}Span<Swift{{::|\.}}Cell<Swift{{::|\.}}CInt>>, _ tracked: borrowing References{{::|\.}}Tracked) -> Swift{{::|\.}}CInt{{$}}
// IMPL: define {{.*}}swiftcc i32 @"$s29SafeFFImplReferencesInterface10sumTrackedys5Int32Vs4SpanVys4CellVyADGG_So0F0VtF"(ptr %0, i{{32|64}} %1, ptr {{.*}}%2)
// CLIENT-DAG: function_ref @$s29SafeFFImplReferencesInterface10sumTrackedys5Int32Vs4SpanVys4CellVyADGG_So0F0VtF : $@convention(thin) (@guaranteed Span<Cell<Int32>>, @in_guaranteed Tracked) -> Int32
@unsafe @cxx @implementation
public func sumTracked(
  _ p: Span<Cell<CInt>>, _ tracked: borrowing Tracked
) -> CInt {
  return CInt(p.count) + tracked.value
}
