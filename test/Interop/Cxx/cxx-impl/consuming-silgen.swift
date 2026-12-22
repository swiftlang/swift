// The prolog binds a `consuming` parameter of non-trivial C++ class type to a
// box. Under the Itanium ABI the C++ caller owns the argument (`@in_cxx`), so
// the prolog moves it into the box with a synthesized C++ function. Under the
// Microsoft ABI the callee owns the argument (`@in`), so the prolog takes it.

// RUN: %target-swift-emit-silgen \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -I %S%{fs-sep}Inputs \
// RUN:   %s | %FileCheck %s --check-prefixes=CHECK,CHECK-%target-abi

// REQUIRES: swift_feature_CxxImplementation

import Consuming

// int consumesMoveOnly(MoveOnly m);
// CHECK-LABEL: sil [asmname "{{.*}}consumesMoveOnly{{.*}}"] [ossa] @$s{{.*}}16consumesMoveOnly{{.*}}To :
// CHECK-SYSV-SAME: $@convention(c) (@in_cxx MoveOnly) -> Int32 {
// CHECK-WIN-SAME:  $@convention(c) (@in MoveOnly) -> Int32 {
// CHECK:       bb0([[ARG:%.*]] : $*MoveOnly):
// CHECK:         [[BOX:%.*]] = alloc_box ${ var MoveOnly }, var, name "m"
// CHECK:         [[BORROW:%.*]] = begin_borrow [lexical] [var_decl] [[BOX]]
// CHECK:         [[ADDR:%.*]] = project_box [[BORROW]]
// CHECK-SYSV:      [[MOVE:%.*]] = function_ref @{{.*}}__swift_interopMove_{{.*}} : $@convention(c) (@inout MoveOnly) -> @out MoveOnly
// CHECK-SYSV-NEXT: apply [[MOVE]]([[ADDR]], [[ARG]])
// CHECK-WIN-NEXT:  copy_addr [take] [[ARG]] to [init] [[ADDR]]
// CHECK-NOT:     copy_addr [[ARG]]
// CHECK:       } // end sil function
@cxx @implementation
public func consumesMoveOnly(_ m: consuming MoveOnly) -> Int32 { return m.value }

// int consumesTracked(Tracked t);
// A copyable class's box holds a `@moveOnly` wrapper, which the destination
// address unwraps.
// CHECK-LABEL: sil [asmname "{{.*}}consumesTracked{{.*}}"] [ossa] @$s{{.*}}15consumesTracked{{.*}}To :
// CHECK-SYSV-SAME: $@convention(c) (@in_cxx Tracked) -> Int32 {
// CHECK-WIN-SAME:  $@convention(c) (@in Tracked) -> Int32 {
// CHECK:       bb0([[ARG:%.*]] : @noImplicitCopy @_eagerMove $*Tracked):
// CHECK:         [[BOX:%.*]] = alloc_box ${ var @moveOnly Tracked }, var, name "t"
// CHECK:         [[ADDR:%.*]] = project_box
// CHECK-NEXT:    [[UNWRAPPED:%.*]] = moveonlywrapper_to_copyable_addr [[ADDR]]
// CHECK-SYSV:      [[MOVE:%.*]] = function_ref @{{.*}}__swift_interopMove_{{.*}} : $@convention(c) (@inout Tracked) -> @out Tracked
// CHECK-SYSV-NEXT: apply [[MOVE]]([[UNWRAPPED]], [[ARG]])
// CHECK-WIN-NEXT:  copy_addr [take] [[ARG]] to [init] [[UNWRAPPED]]
// CHECK-NOT:     copy_addr [[ARG]]
// CHECK:       } // end sil function
@cxx @implementation
public func consumesTracked(_ t: consuming Tracked) -> Int32 { return t.value }
