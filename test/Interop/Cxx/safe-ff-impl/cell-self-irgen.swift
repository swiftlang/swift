// A safe `@cxx @implementation` function in an extension of a `Ref` of a cell
// is a method of the `Ref` with a Swift symbol. Its generated peer defines the
// method of the C++ class and passes `this` on as `self`. No macro plugin is
// needed.

// RUN: %target-swift-emit-ir \
// RUN:   -module-name main \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s --check-prefixes=CHECK,CHECK-%target-abi

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import CellSelf


// The vtable is emitted with the virtual method that is its key function.

// CHECK-SYSV: @_ZTV5Shape = {{(dso_local )?}}constant { [4 x ptr] } { [4 x ptr] [ptr null, ptr @_ZTI5Shape, ptr @_ZNK5Shape4areaEPKii{{(\.ptrauth(\.[0-9]+)?)?}}, ptr @_ZN5Shape4growEPii{{(\.ptrauth(\.[0-9]+)?)?}}] }


extension Ref<Cell<Counter>> {
  // int Counter::sum(const int *p, int n) const;
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK7Counter3sumEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?sum@Counter@@QEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$ss3RefV4mains4CellVySo7CounterVGRszlE3sumys5Int32Vs4SpanVyAEyAKGGF"(ptr {{.*}}, i{{32|64}} {{.*}}, ptr %0)
  // CHECK: define {{.*}}swiftcc i32 @"$ss3RefV4mains4CellVySo7CounterVGRszlE3sumys5Int32Vs4SpanVyAEyAKGGF"(ptr %0, i{{32|64}} %1, ptr %2)
  @cxx @implementation
  public func sum(_ p: Span<Cell<CInt>>) -> CInt { value.value.count }
}

extension Ref<MutableCell<Counter>> {
  // void Counter::fill(int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}void @_ZN7Counter4fillEPii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}void @"?fill@Counter@@QEAAXPEAHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc void @"$ss3RefV4mains11MutableCellVySo7CounterVGRszlE4fillyys4SpanVyAEys5Int32VGGF"(ptr {{.*}}, i{{32|64}} {{.*}}, ptr %0)
  // CHECK: define {{.*}}swiftcc void @"$ss3RefV4mains11MutableCellVySo7CounterVGRszlE4fillyys4SpanVyAEys5Int32VGGF"(ptr %0, i{{32|64}} %1, ptr %2)
  @cxx @implementation
  public func fill(_ p: Span<MutableCell<CInt>>) {}
}

// A const and a non-const overload.

extension Ref<Cell<Counter>> {
  // int Counter::which(const int *p, int n) const;
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK7Counter5whichEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?which@Counter@@QEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$ss3RefV4mains4CellVySo7CounterVGRszlE5whichys5Int32Vs4SpanVyAEyAKGGF"(
  // CHECK: define {{.*}}swiftcc i32 @"$ss3RefV4mains4CellVySo7CounterVGRszlE5whichys5Int32Vs4SpanVyAEyAKGGF"(
  @cxx @implementation
  public func which(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

extension Ref<MutableCell<Counter>> {
  // int Counter::which(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZN7Counter5whichEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?which@Counter@@QEAAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$ss3RefV4mains11MutableCellVySo7CounterVGRszlE5whichys5Int32Vs4SpanVys0D0VyAKGGF"(
  // CHECK: define {{.*}}swiftcc i32 @"$ss3RefV4mains11MutableCellVySo7CounterVGRszlE5whichys5Int32Vs4SpanVys0D0VyAKGGF"(
  @cxx @implementation
  public func which(_ p: Span<Cell<CInt>>) -> CInt { 1 }
}

// A class that is not trivially copyable. The peer makes no copy.

extension Ref<Cell<Tracked>> {
  // int Tracked::sum(const int *p, int n) const;
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK7Tracked3sumEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?sum@Tracked@@QEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK-NOT: {{_ZN7TrackedC|[?][?]0Tracked@@}}
  // CHECK: call swiftcc i32 @"$ss3RefV4mains4CellVySo7TrackedVGRszlE3sumys5Int32Vs4SpanVyAEyAKGGF"(ptr {{.*}}, i{{32|64}} {{.*}}, ptr %0)
  // CHECK: define {{.*}}swiftcc i32 @"$ss3RefV4mains4CellVySo7TrackedVGRszlE3sumys5Int32Vs4SpanVyAEyAKGGF"(
  @cxx @implementation
  public func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

// A virtual method.

extension Ref<Cell<Shape>> {
  // virtual int Shape::area(const int *p, int n) const, the key function.
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK5Shape4areaEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?area@Shape@@UEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$ss3RefV4mains4CellVySo5ShapeVGRszlE4areays5Int32Vs4SpanVyAEyAKGGF"(ptr {{.*}}, i{{32|64}} {{.*}}, ptr %0)
  // CHECK: define {{.*}}swiftcc i32 @"$ss3RefV4mains4CellVySo5ShapeVGRszlE4areays5Int32Vs4SpanVyAEyAKGGF"(
  @cxx @implementation
  public func area(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A Swift caller reaches the safe function directly, not through C++.

// CHECK-LABEL: define {{.*}}swiftcc i32 @"$s4main7callSumys5Int32Vs3RefVys4CellVySo7CounterVGG_s4SpanVyAHyADGGtF"(
// CHECK: call swiftcc i32 @"$ss3RefV4mains4CellVySo7CounterVGRszlE3sumys5Int32Vs4SpanVyAEyAKGGF"(
// CHECK-NOT: {{Counter3sumEPKii|[?]sum@Counter@@}}
// CHECK: ret i32
public func callSum(
  _ counter: Ref<Cell<Counter>>, _ span: Span<Cell<CInt>>
) -> CInt {
  return counter.sum(span)
}
