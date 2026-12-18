// A safe `@cxx @implementation` function that implements a virtual C++ method
// is a method with a Swift symbol. Its generated peer defines the method of
// the class, which the vtable names, and a key function brings its class's
// vtable and type information. Swift code calls the method through the
// vtable. No macro plugin is needed.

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

import Virtual


// The Microsoft ABI has no key functions, so it gets no vftables.

// CHECK-SYSV: @_ZTV5Shape = {{(dso_local )?}}constant { [7 x ptr] } { [7 x ptr] [ptr null, ptr @_ZTI5Shape, ptr @_ZNK5Shape4areaEPKii{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZN5Shape4fillEPii{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZNK5Shape6nativeEPKii{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZNK5Shape5totalEPKii{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZNK5Shape5totalEPKxi{{(\.ptrauth(\.[0-9]+)?)?}}] }
// CHECK-SYSV: @_ZTI5Shape = {{(dso_local )?}}constant { ptr, ptr } { ptr {{(getelementptr inbounds \(i8, ptr )?}}@_ZTVN10__cxxabiv117__class_type_infoE{{(, (i32 8|i64 16)\)|\.ptrauth)}}, ptr @_ZTS5Shape }

// CHECK-SYSV: @_ZTV6Square = {{(dso_local )?}}constant { [8 x ptr] } { [8 x ptr] [ptr null, ptr @_ZTI6Square, ptr @_ZNK6Square4areaEPKii{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZN6Square4fillEPii{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZNK6Square6nativeEPKii{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZNK5Shape5totalEPKii{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZNK5Shape5totalEPKxi{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZNK6Square7cornersEPKii{{(\.ptrauth(\.[0-9]+)?)?}}] }
// CHECK-SYSV: @_ZTI6Square = {{(dso_local )?}}constant { ptr, ptr, ptr } { ptr {{(getelementptr inbounds \(i8, ptr )?}}@_ZTVN10__cxxabiv120__si_class_type_infoE{{(, (i32 8|i64 16)\)|\.ptrauth)}}, ptr @_ZTS6Square, ptr @_ZTI5Shape }

// CHECK-SYSV: @_ZTV6Animal = {{(dso_local )?}}constant { [5 x ptr] } { [5 x ptr] [ptr null, ptr @_ZTI6Animal, ptr @_ZNK6Animal5soundEPKii{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZN6Animal4feedEPii{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZNK6Animal8unmarkedEPKii{{(\.ptrauth(\.[0-9]+)?)?}}] }
// CHECK-SYSV: @_ZTI6Animal = {{(dso_local )?}}constant { ptr, ptr } { ptr {{(getelementptr inbounds \(i8, ptr )?}}@_ZTVN10__cxxabiv117__class_type_infoE{{(, (i32 8|i64 16)\)|\.ptrauth)}}, ptr @_ZTS6Animal }


// The peer passes the object the method was called on, a pointer in C++, on
// as `self`.

extension Shape {
  // virtual int Shape::area(const int *p, int n) const; the key function.
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK5Shape4areaEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?area@Shape@@UEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$sSo5ShapeV4mainE4areays5Int32Vs4SpanVys4CellVyAFGGF"({{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK: define {{.*}}swiftcc i32 @"$sSo5ShapeV4mainE4areays5Int32Vs4SpanVys4CellVyAFGGF"(ptr %0, i{{32|64}} %1, ptr {{.*}}swiftself {{.*}}%2)
  @cxx @implementation
  public func area(_ p: Span<Cell<CInt>>) -> CInt { sides }
}

extension Square {
  // int Square::area(const int *p, int n) const override; the key function.
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK6Square4areaEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?area@Square@@UEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$sSo6SquareV4mainE4areays5Int32Vs4SpanVys4CellVyAFGGF"({{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK: define {{.*}}swiftcc i32 @"$sSo6SquareV4mainE4areays5Int32Vs4SpanVys4CellVyAFGGF"(
  @cxx @implementation
  public override func area(_ p: Span<Cell<CInt>>) -> CInt { 4 }
}

// A value type.

extension Animal {
  // virtual int Animal::sound(const int *p, int n) const; the key function.
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK6Animal5soundEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?sound@Animal@@UEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$sSo6AnimalV4mainE5soundys5Int32Vs4SpanVys4CellVyAFGGF"({{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK: define {{.*}}swiftcc i32 @"$sSo6AnimalV4mainE5soundys5Int32Vs4SpanVys4CellVyAFGGF"(
  @unsafe @cxx @implementation
  public func sound(_ p: Span<Cell<CInt>>) -> CInt { legs }
}


// A Swift caller calls the C++ method, through the thunk that dispatches, not
// the safe function.

// CHECK-LABEL: define {{.*}}swiftcc i32 @"$s4main8callAreays5Int32VSo5ShapeV_SPyADGtF"(
// CHECK-NOT: @"$sSo5ShapeV4mainE4area
// CHECK: {{call|invoke}} {{.*}}i32 @{{.*}}__synthesizedVirtualCall_area{{.*}}(ptr %0, ptr %1, i32 1)
// CHECK-NOT: @"$sSo5ShapeV4mainE4area
// CHECK: ret i32
public func callArea(_ shape: Shape, _ p: UnsafePointer<CInt>) -> CInt {
  return shape.area(p, 1)
}
