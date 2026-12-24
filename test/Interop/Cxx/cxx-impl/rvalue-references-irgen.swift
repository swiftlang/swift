// A `consuming` implementation of a `T &&` parameter or of the `this` of an
// `&&`-qualified method moves the C++ caller's object into a local with a
// synthesized C++ function and destroys only the local. The caller destroys
// its moved-from object, under both the Itanium and the Microsoft ABI.

// RUN: %target-swift-emit-ir \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -I %S%{fs-sep}Inputs \
// RUN:   %s | %FileCheck %s --check-prefixes=CHECK,CHECK-%target-abi

// REQUIRES: swift_feature_CxxImplementation

import RValueReferences

// int readsMovable(Movable &&m);
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z12readsMovableO7Movable(ptr %0)
// CHECK-WIN-LABEL:  define{{.*}} i32 @"?readsMovable@@YAH$$QEAUMovable@@@Z"(ptr %0)
// CHECK:     {{call|invoke}} void @[[MOVE_MOVABLE:[^(]*__swift_interopMove_[^(]*]](ptr {{[^,]*}}[[LOCAL:%[^ ,)]+]], ptr %0)
// CHECK-NOT: @{{_ZN7MovableD1Ev|"\?\?1Movable@@QEAA@XZ"}}(ptr %0)
// CHECK:     call {{.*}}@{{_ZN7MovableD1Ev|"\?\?1Movable@@QEAA@XZ"}}(ptr [[LOCAL]])
// CHECK-NOT: @{{_ZN7MovableD1Ev|"\?\?1Movable@@QEAA@XZ"}}(ptr %0)
// CHECK:     ret i32
// CHECK:       define internal void @[[MOVE_MOVABLE]](
// CHECK:     call {{.*}}@{{_ZN7MovableC1EOS_|"\?\?0Movable@@QEAA@\$\$QEAU0@@Z"}}(
@cxx @implementation
public func readsMovable(consuming m: consuming Movable) -> CInt {
  return m.value
}

// int readsMoveOnly(MoveOnly &&m);
// The move constructor is `noexcept`, and so is the synthesized function.
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z13readsMoveOnlyO8MoveOnly(ptr %0)
// CHECK-WIN-LABEL:  define{{.*}} i32 @"?readsMoveOnly@@YAH$$QEAUMoveOnly@@@Z"(ptr %0)
// CHECK:     call void @{{[^(]*}}__swift_interopMove_{{[^(]*}}(ptr {{[^,]*}}[[LOCAL:%[^ ,)]+]], ptr %0)
// CHECK-NOT: @{{_ZN8MoveOnlyD1Ev|"\?\?1MoveOnly@@QEAA@XZ"}}(ptr %0)
// CHECK:     call {{.*}}@{{_ZN8MoveOnlyD1Ev|"\?\?1MoveOnly@@QEAA@XZ"}}(ptr [[LOCAL]])
// CHECK:     ret i32
@cxx @implementation
public func readsMoveOnly(consuming m: consuming MoveOnly) -> CInt {
  return m.value
}

// int incrementsInt(int &&x);
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z13incrementsIntOi(ptr %0)
// CHECK-WIN-LABEL:  define{{.*}} i32 @"?incrementsInt@@YAH$$QEAH@Z"(ptr %0)
// CHECK-NOT: __swift_interopMove_
// CHECK:     load i32, ptr
// CHECK-NOT: __swift_interopMove_
// CHECK:     ret i32
@cxx @implementation
public func incrementsInt(consuming x: consuming CInt) -> CInt {
  return x
}

// int readsConstMovable(const Movable &&m);
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z17readsConstMovableOK7Movable(ptr %0)
// CHECK-WIN-LABEL:  define{{.*}} i32 @"?readsConstMovable@@YAH$$QEBUMovable@@@Z"(ptr %0)
// CHECK-NOT: __swift_interopMove_
// CHECK-NOT: @{{_ZN7MovableD1Ev|"\?\?1Movable@@QEAA@XZ"}}(
// CHECK:     ret i32
@unsafe @cxx @implementation
public func readsConstMovable(consuming m: borrowing Movable) -> CInt {
  return m.value
}

extension Widget {
  // int Widget::readsThis() &&;
  // CHECK-SYSV-LABEL: define{{.*}} i32 @_ZNO6Widget9readsThisEv(ptr %0)
  // CHECK-WIN-LABEL:  define{{.*}} i32 @"?readsThis@Widget@@QEHAAHXZ"(ptr %0)
  // CHECK:     {{call|invoke}} void @{{[^(]*}}__swift_interopMove_{{[^(]*}}(ptr {{[^,]*}}[[LOCAL:%[^ ,)]+]], ptr %0)
  // CHECK-NOT: @{{_ZN6WidgetD1Ev|"\?\?1Widget@@QEAA@XZ"}}(ptr %0)
  // CHECK:     call {{.*}}@{{_ZN6WidgetD1Ev|"\?\?1Widget@@QEAA@XZ"}}(ptr [[LOCAL]])
  // CHECK-NOT: @{{_ZN6WidgetD1Ev|"\?\?1Widget@@QEAA@XZ"}}(ptr %0)
  // CHECK:     ret i32
  @cxx @implementation
  public consuming func readsThis() -> CInt { return value }

  // int Widget::readsConstThis() const &&;
  // CHECK-SYSV-LABEL: define{{.*}} i32 @_ZNKO6Widget14readsConstThisEv(ptr %0)
  // CHECK-WIN-LABEL:  define{{.*}} i32 @"?readsConstThis@Widget@@QEHBAHXZ"(ptr %0)
  // CHECK-NOT: __swift_interopMove_
  // CHECK-NOT: @{{_ZN6WidgetD1Ev|"\?\?1Widget@@QEAA@XZ"}}(
  // CHECK:     ret i32
  @unsafe @cxx @implementation
  public func readsConstThis() -> CInt { return value }
}

extension Trivial {
  // int Trivial::readsThis() &&;
  // CHECK-SYSV-LABEL: define{{.*}} i32 @_ZNO7Trivial9readsThisEv(ptr %0)
  // CHECK-WIN-LABEL:  define{{.*}} i32 @"?readsThis@Trivial@@QEHAAHXZ"(ptr %0)
  // CHECK-NOT: __swift_interopMove_
  // CHECK:     load i32, ptr
  // CHECK-NOT: __swift_interopMove_
  // CHECK:     ret i32
  @cxx @implementation
  public consuming func readsThis() -> CInt { return value }
}
