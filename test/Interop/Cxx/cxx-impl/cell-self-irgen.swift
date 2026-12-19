// A `self` that is a `Ref` of a cell is the `this` pointer of the C++
// method: the method is emitted under the C++ symbol with the C++ method
// ABI, and the body accesses the object through the pointer.

// RUN: %target-swift-emit-ir \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s --check-prefixes=CHECK,CHECK-%target-abi

// REQUIRES: swift_feature_CxxImplementation

import CellSelf

// The vtable is emitted with the virtual method that is its key function.
// CHECK-SYSV: @_ZTV5Shape = {{(dso_local )?}}constant { [4 x ptr] } { [4 x ptr] [ptr null, ptr @_ZTI5Shape, ptr @_ZNK5Shape4areaEv{{(\.ptrauth)?}}, ptr @_ZN5Shape4growEi{{(\.ptrauth)?}}] }

extension Ref<MutableCell<Counter>> {
  // void Counter::bump(int by);
  // CHECK-SYSV-LABEL: define{{.*}} void @_ZN7Counter4bumpEi(ptr %0, i32 %1)
  // CHECK-WIN-LABEL: define{{.*}} void @"?bump@Counter@@QEAAXH@Z"(ptr %0, i32 %1)
  // CHECK:         [[SELF:%.*]] = getelementptr inbounds{{.*}} %Ts3RefVys11MutableCellVySo7CounterVGG, ptr
  // CHECK-NEXT:    store ptr %0, ptr [[SELF]]
  @cxx @implementation
  public func bump(_ by: CInt) { value.value.count = by }

  // int Counter::which();
  // CHECK-SYSV-LABEL: define{{.*}} i32 @_ZN7Counter5whichEv(ptr %0)
  // CHECK-WIN-LABEL: define{{.*}} i32 @"?which@Counter@@QEAAHXZ"(ptr %0)
  @cxx @implementation
  public func which() -> CInt { 1 }
}

extension Ref<Cell<Counter>> {
  // int Counter::which() const;
  // CHECK-SYSV-LABEL: define{{.*}} i32 @_ZNK7Counter5whichEv(ptr %0)
  // CHECK-WIN-LABEL: define{{.*}} i32 @"?which@Counter@@QEBAHXZ"(ptr %0)
  // CHECK:         [[SELF:%.*]] = getelementptr inbounds{{.*}} %Ts3RefVys4CellVySo7CounterVGG, ptr
  // CHECK-NEXT:    store ptr %0, ptr [[SELF]]
  // CHECK:         [[THIS:%.*]] = load ptr, ptr
  // CHECK-NEXT:    [[COUNT:%.*]] = getelementptr inbounds{{.*}} %TSo7CounterV, ptr [[THIS]]
  // CHECK-NEXT:    [[COUNT_VALUE:%.*]] = getelementptr inbounds{{.*}} %Ts5Int32V, ptr [[COUNT]]
  // CHECK-NEXT:    [[RESULT:%.*]] = load i32, ptr [[COUNT_VALUE]]
  // CHECK:         ret i32 [[RESULT]]
  @cxx @implementation
  public func which() -> CInt { value.value.count }
}

extension Ref<Cell<Holder>> {
  // Triple Holder::spread(int k) const;
  // CHECK-SYSV-LABEL: define{{.*}} void @_ZNK6Holder6spreadEi(ptr {{[^,]*}}sret{{[^,]*}} %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define{{.*}} @"?spread@Holder@@QEBA?AUTriple@@H@Z"(ptr %0, ptr {{[^,]*}}sret
  // CHECK:         [[SELF:%.*]] = getelementptr inbounds{{.*}} %Ts3RefVys4CellVySo6HolderVGG, ptr
  // CHECK-SYSV-NEXT: store ptr %1, ptr [[SELF]]
  // CHECK-WIN-NEXT: store ptr %0, ptr [[SELF]]
  @cxx @implementation
  public func spread(_ k: CInt) -> Triple {
    let v = CLongLong(value.value.value)
    return Triple(a: v, b: v, c: v)
  }
}

extension Ref<Cell<Shape>> {
  // virtual int Shape::area() const;
  // CHECK-SYSV-LABEL: define{{.*}} i32 @_ZNK5Shape4areaEv(ptr {{.*}}%0)
  // CHECK-WIN-LABEL: define{{.*}} i32 @"?area@Shape@@UEBAHXZ"(ptr {{.*}}%0)
  @cxx @implementation
  public func area() -> CInt { value.value.sides }
}

// Swift-side calls target the same symbols.
// CHECK-LABEL: define{{.*}} swiftcc i32 @"$s{{.*}}11swiftCallerys5Int32VSo7CounterVzF"
// CHECK-SYSV:   invoke void @_ZN7Counter4bumpEi(ptr %0, i32 2)
// CHECK-SYSV:   invoke i32 @_ZNK7Counter5whichEv(ptr %0)
public func swiftCaller(_ counter: inout Counter) -> CInt {
  counter.bump(CInt(2))
  return counter.which()
}
