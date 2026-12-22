// A `consuming` parameter of non-trivial C++ class type owns its value. Under
// the Itanium ABI the caller destroys the argument, so the implementation moves
// it into a local with a synthesized C++ function and destroys only the local.
// Under the Microsoft ABI the implementation destroys the argument itself.

// RUN: %target-swift-emit-ir \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -I %S%{fs-sep}Inputs \
// RUN:   %s | %FileCheck %s --check-prefixes=CHECK,CHECK-%target-abi

// REQUIRES: swift_feature_CxxImplementation

import Consuming

// int consumesMoveOnly(MoveOnly m);
// The move constructor is `noexcept`, and so is the synthesized function.
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z16consumesMoveOnly8MoveOnly(ptr %0)
// CHECK-SYSV:   call void @[[MOVE_MOVEONLY:_ZL[0-9]+__swift_interopMove_[^(]*]](ptr {{[^,]*}}[[LOCAL:%[^ ,)]+]], ptr {{[^,]*}}%0)
// CHECK-SYSV-NOT: @_ZN8MoveOnlyD1Ev(ptr {{[^,]*}}%0)
// CHECK-SYSV:   call {{.*}}@_ZN8MoveOnlyD1Ev(ptr {{[^,]*}}[[LOCAL]])
// CHECK-SYSV-NOT: @_ZN8MoveOnlyD1Ev(ptr {{[^,]*}}%0)
// CHECK-SYSV:   ret i32
// CHECK-SYSV:       define internal void @[[MOVE_MOVEONLY]](ptr {{.*}}sret{{.*}} %agg.result, ptr {{.*}} %0)
// CHECK-SYSV:   call {{.*}}@_ZN8MoveOnlyC1EOS_(ptr {{.*}}%agg.result, ptr
// CHECK-WIN-LABEL: define{{.*}} i32 @"?consumesMoveOnly@@YAHUMoveOnly@@@Z"(ptr %0)
// CHECK-WIN:    call {{.*}}@"??1MoveOnly@@QEAA@XZ"(ptr {{[^,]*}}%0)
// CHECK-WIN:    ret i32
@cxx @implementation
public func consumesMoveOnly(_ m: consuming MoveOnly) -> Int32 { return m.value }

// int consumesMovable(Movable m);
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z15consumesMovable7Movable(ptr %0)
// CHECK-SYSV:   {{call|invoke}} void @[[MOVE_MOVABLE:_ZL[0-9]+__swift_interopMove_[^(]*]](ptr {{[^,]*}}, ptr {{[^,]*}}%0)
// CHECK-SYSV-NOT: @_ZN7MovableD1Ev(ptr {{[^,]*}}%0)
// CHECK-SYSV:   ret i32
// CHECK-SYSV:       define internal void @[[MOVE_MOVABLE]](
// CHECK-SYSV:   call {{.*}}@_ZN7MovableC1EOS_(
// CHECK-WIN-LABEL: define{{.*}} i32 @"?consumesMovable@@YAHUMovable@@@Z"(ptr %0)
// CHECK-WIN:    call {{.*}}@"??1Movable@@QEAA@XZ"(ptr {{[^,]*}}%0)
@cxx @implementation
public func consumesMovable(_ m: consuming Movable) -> Int32 { return m.value }

// int consumesTracked(Tracked t);
// Tracked has no move constructor, so its copy constructor moves the argument.
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z15consumesTracked7Tracked(ptr %0)
// CHECK-SYSV:   {{call|invoke}} void @[[MOVE_TRACKED:_ZL[0-9]+__swift_interopMove_[^(]*]](ptr {{[^,]*}}, ptr {{[^,]*}}%0)
// CHECK-SYSV-NOT: @_ZN7TrackedD1Ev(ptr {{[^,]*}}%0)
// CHECK-SYSV:   ret i32
// CHECK-SYSV:       define internal void @[[MOVE_TRACKED]](
// CHECK-SYSV:   call {{.*}}@_ZN7TrackedC1ERKS_(
// CHECK-WIN-LABEL: define{{.*}} i32 @"?consumesTracked@@YAHUTracked@@@Z"(ptr %0)
// CHECK-WIN:    call {{.*}}@"??1Tracked@@QEAA@XZ"(ptr {{[^,]*}}%0)
@cxx @implementation
public func consumesTracked(_ t: consuming Tracked) -> Int32 { return t.value }
