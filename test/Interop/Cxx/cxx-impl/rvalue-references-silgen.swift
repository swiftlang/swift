// The prolog moves a C++ class from a `T &&` argument, or from the `this` of an
// `&&`-qualified method, into a box with a synthesized C++ function. It copies
// a trivial value unless it is move-only. The C++ caller still owns the
// argument (`@in_cxx`) under both the Itanium and the Microsoft ABI.

// RUN: %target-swift-emit-silgen \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -I %S%{fs-sep}Inputs \
// RUN:   %s | %FileCheck %s --check-prefixes=CHECK,CHECK-%target-abi

// REQUIRES: swift_feature_CxxImplementation

import RValueReferences

// int readsMovable(Movable &&m);
// CHECK-SYSV-LABEL: sil [asmname "_Z12readsMovableO7Movable"] [ossa] @$s{{.*}}12readsMovable{{.*}}To :
// CHECK-WIN-LABEL:  sil [asmname "?readsMovable@@YAH$$QEAUMovable@@@Z"] [ossa] @$s{{.*}}12readsMovable{{.*}}To :
// CHECK-SAME:    $@convention(c) (@in_cxx Movable) -> Int32 {
// CHECK:       bb0([[ARG:%.*]] : @noImplicitCopy @_eagerMove $*Movable):
// CHECK:         [[BOX:%.*]] = alloc_box ${ var @moveOnly Movable }, var, name "m"
// CHECK:         [[ADDR:%.*]] = project_box
// CHECK-NEXT:    [[UNWRAPPED:%.*]] = moveonlywrapper_to_copyable_addr [[ADDR]]
// CHECK:         [[MOVE:%.*]] = function_ref @{{.*}}__swift_interopMove_{{.*}} : $@convention(c) (@inout Movable) -> @out Movable
// CHECK-NEXT:    apply [[MOVE]]([[UNWRAPPED]], [[ARG]])
// CHECK-NOT:     [[ARG]]
// CHECK:       } // end sil function
@cxx @implementation
public func readsMovable(consuming m: consuming Movable) -> CInt {
  return m.value
}

// int readsMoveOnly(MoveOnly &&m);
// CHECK-SYSV-LABEL: sil [asmname "_Z13readsMoveOnlyO8MoveOnly"] [ossa] @$s{{.*}}13readsMoveOnly{{.*}}To :
// CHECK-WIN-LABEL:  sil [asmname "?readsMoveOnly@@YAH$$QEAUMoveOnly@@@Z"] [ossa] @$s{{.*}}13readsMoveOnly{{.*}}To :
// CHECK-SAME:    $@convention(c) (@in_cxx MoveOnly) -> Int32 {
// CHECK:       bb0([[ARG:%.*]] : $*MoveOnly):
// CHECK:         [[BOX:%.*]] = alloc_box ${ var MoveOnly }, var, name "m"
// CHECK:         [[ADDR:%.*]] = project_box
// CHECK:         [[MOVE:%.*]] = function_ref @{{.*}}__swift_interopMove_{{.*}} : $@convention(c) (@inout MoveOnly) -> @out MoveOnly
// CHECK-NEXT:    apply [[MOVE]]([[ADDR]], [[ARG]])
// CHECK-NOT:     [[ARG]]
// CHECK:       } // end sil function
@cxx @implementation
public func readsMoveOnly(consuming m: consuming MoveOnly) -> CInt {
  return m.value
}

// int incrementsTrivialMoveOnly(TrivialMoveOnly &&m);
// A class with a deleted copy constructor is address-only under the Microsoft
// ABI even if its move is trivial.
// CHECK-SYSV-LABEL: sil [asmname "_Z25incrementsTrivialMoveOnlyO15TrivialMoveOnly"] [ossa] @$s{{.*}}25incrementsTrivialMoveOnly{{.*}}To :
// CHECK-WIN-LABEL:  sil [asmname "?incrementsTrivialMoveOnly@@YAH$$QEAUTrivialMoveOnly@@@Z"] [ossa] @$s{{.*}}25incrementsTrivialMoveOnly{{.*}}To :
// CHECK-SAME:    $@convention(c) (@in_cxx TrivialMoveOnly) -> Int32 {
// CHECK:       bb0([[ARG:%.*]] : $*TrivialMoveOnly):
// CHECK:         [[BOX:%.*]] = alloc_box ${ var TrivialMoveOnly }, var, name "m"
// CHECK:         [[ADDR:%.*]] = project_box
// CHECK-SYSV:    [[MOVE:%.*]] = function_ref @{{.*}}__swift_interopMove_{{.*}} : $@convention(c) (@inout TrivialMoveOnly) -> @owned TrivialMoveOnly
// CHECK-SYSV-NEXT: [[MOVED:%.*]] = apply [[MOVE]]([[ARG]])
// CHECK-SYSV-NEXT: store [[MOVED]] to [init] [[ADDR]]
// CHECK-WIN:     [[MOVE:%.*]] = function_ref @{{.*}}__swift_interopMove_{{.*}} : $@convention(c) (@inout TrivialMoveOnly) -> @out TrivialMoveOnly
// CHECK-WIN-NEXT: apply [[MOVE]]([[ADDR]], [[ARG]])
// CHECK-NOT:     [[ARG]]
// CHECK:       } // end sil function
@cxx @implementation
public func incrementsTrivialMoveOnly(consuming m: consuming TrivialMoveOnly)
  -> CInt {
  return m.value
}

// int incrementsInt(int &&x);
// CHECK-SYSV-LABEL: sil [asmname "_Z13incrementsIntOi"] [ossa] @$s{{.*}}13incrementsInt{{.*}}To :
// CHECK-WIN-LABEL:  sil [asmname "?incrementsInt@@YAH$$QEAH@Z"] [ossa] @$s{{.*}}13incrementsInt{{.*}}To :
// CHECK-SAME:    $@convention(c) (@in_cxx Int32) -> Int32 {
// CHECK:       bb0([[ARG:%.*]] : @noImplicitCopy @_eagerMove $*Int32):
// CHECK-NEXT:    [[VALUE:%.*]] = load [trivial] [[ARG]]
// CHECK-NEXT:    alloc_box ${ var @moveOnly Int32 }, var, name "x"
// CHECK:         store [[VALUE]] to [trivial]
// CHECK-NOT:     __swift_interopMove_
// CHECK:       } // end sil function
@cxx @implementation
public func incrementsInt(consuming x: consuming CInt) -> CInt {
  return x
}

// int readsConstMovable(const Movable &&m);
// CHECK-SYSV-LABEL: sil [asmname "_Z17readsConstMovableOK7Movable"] [ossa] @$s{{.*}}17readsConstMovable{{.*}}To :
// CHECK-WIN-LABEL:  sil [asmname "?readsConstMovable@@YAH$$QEBUMovable@@@Z"] [ossa] @$s{{.*}}17readsConstMovable{{.*}}To :
// CHECK-SAME:    $@convention(c) (@in_guaranteed Movable) -> Int32 {
// CHECK-NOT:     alloc_box
// CHECK-NOT:     __swift_interopMove_
// CHECK:       } // end sil function
@unsafe @cxx @implementation
public func readsConstMovable(consuming m: borrowing Movable) -> CInt {
  return m.value
}

// int readsObject(Object &&o);
// CHECK-SYSV-LABEL: sil [asmname "_Z11readsObjectO6Object"] [ossa] @$s{{.*}}11readsObject{{.*}}To :
// CHECK-WIN-LABEL:  sil [asmname "?readsObject@@YAH$$QEAUObject@@@Z"] [ossa] @$s{{.*}}11readsObject{{.*}}To :
// CHECK-SAME:    $@convention(c) (Object) -> Int32 {
@cxx @implementation
public func readsObject(consuming o: Object) -> CInt {
  return o.value
}

extension Widget {
  // int Widget::readsThis() &&;
  // CHECK-SYSV-LABEL: sil [asmname "_ZNO6Widget9readsThisEv"] [ossa] @$sSo6WidgetV{{.*}}9readsThis{{.*}}To :
  // CHECK-WIN-LABEL:  sil [asmname "?readsThis@Widget@@QEHAAHXZ"] [ossa] @$sSo6WidgetV{{.*}}9readsThis{{.*}}To :
  // CHECK-SAME:    $@convention(cxx_method) (@in_cxx Widget) -> Int32 {
  // CHECK:       bb0([[ARG:%.*]] : @noImplicitCopy @_eagerMove $*Widget):
  // CHECK:         alloc_box ${ var @moveOnly Widget }, var, name "self"
  // CHECK:         [[ADDR:%.*]] = project_box
  // CHECK-NEXT:    [[UNWRAPPED:%.*]] = moveonlywrapper_to_copyable_addr [[ADDR]]
  // CHECK:         [[MOVE:%.*]] = function_ref @{{.*}}__swift_interopMove_{{.*}} : $@convention(c) (@inout Widget) -> @out Widget
  // CHECK-NEXT:    apply [[MOVE]]([[UNWRAPPED]], [[ARG]])
  // CHECK-NOT:     [[ARG]]
  // CHECK:       } // end sil function
  @cxx @implementation
  public consuming func readsThis() -> CInt { return value }

  // int Widget::readsConstThis() const &&;
  // The `this` of a `const &&` method is used in place.
  // CHECK-SYSV-LABEL: sil [asmname "_ZNKO6Widget14readsConstThisEv"] [ossa] @$sSo6WidgetV{{.*}}14readsConstThis{{.*}}To :
  // CHECK-WIN-LABEL:  sil [asmname "?readsConstThis@Widget@@QEHBAHXZ"] [ossa] @$sSo6WidgetV{{.*}}14readsConstThis{{.*}}To :
  // CHECK-SAME:    $@convention(cxx_method) (@in_cxx Widget) -> Int32 {
  // CHECK:       bb0([[ARG:%.*]] : $*Widget):
  // CHECK-NEXT:    debug_value [[ARG]], let, name "self"
  // CHECK-NEXT:    struct_element_addr [[ARG]], #Widget.value
  // CHECK-NOT:     alloc_box
  // CHECK-NOT:     __swift_interopMove_
  // CHECK:       } // end sil function
  @unsafe @cxx @implementation
  public func readsConstThis() -> CInt { return value }
}

extension TrivialMoveOnly {
  // int TrivialMoveOnly::incrementsThis() &&;
  // CHECK-SYSV-LABEL: sil [asmname "_ZNO15TrivialMoveOnly14incrementsThisEv"] [ossa] @$sSo15TrivialMoveOnlyV{{.*}}14incrementsThis{{.*}}To :
  // CHECK-WIN-LABEL:  sil [asmname "?incrementsThis@TrivialMoveOnly@@QEHAAHXZ"] [ossa] @$sSo15TrivialMoveOnlyV{{.*}}14incrementsThis{{.*}}To :
  // CHECK-SAME:    $@convention(cxx_method) (@in_cxx TrivialMoveOnly) -> Int32 {
  // CHECK:       bb0([[ARG:%.*]] : $*TrivialMoveOnly):
  // CHECK:         alloc_box ${ var TrivialMoveOnly }, var, name "self"
  // CHECK:         [[ADDR:%.*]] = project_box
  // CHECK:         [[MOVE:%.*]] = function_ref @{{.*}}__swift_interopMove_
  // CHECK-SYSV-NEXT: [[MOVED:%.*]] = apply [[MOVE]]([[ARG]])
  // CHECK-SYSV-NEXT: store [[MOVED]] to [init] [[ADDR]]
  // CHECK-WIN-NEXT: apply [[MOVE]]([[ADDR]], [[ARG]])
  // CHECK-NOT:     [[ARG]]
  // CHECK:       } // end sil function
  @cxx @implementation
  public consuming func incrementsThis() -> CInt { return value }
}

extension Trivial {
  // int Trivial::readsThis() &&;
  // CHECK-SYSV-LABEL: sil [asmname "_ZNO7Trivial9readsThisEv"] [ossa] @$sSo7TrivialV{{.*}}9readsThis{{.*}}To :
  // CHECK-WIN-LABEL:  sil [asmname "?readsThis@Trivial@@QEHAAHXZ"] [ossa] @$sSo7TrivialV{{.*}}9readsThis{{.*}}To :
  // CHECK-SAME:    $@convention(cxx_method) (@in_cxx Trivial) -> Int32 {
  // CHECK:       bb0([[ARG:%.*]] : @noImplicitCopy @_eagerMove $*Trivial):
  // CHECK:         alloc_box ${ var @moveOnly Trivial }, var, name "self"
  // CHECK:         [[ADDR:%.*]] = project_box
  // CHECK-NEXT:    [[UNWRAPPED:%.*]] = moveonlywrapper_to_copyable_addr [[ADDR]]
  // CHECK-NEXT:    copy_addr [[ARG]] to [init] [[UNWRAPPED]]
  // CHECK-NOT:     __swift_interopMove_
  // CHECK:       } // end sil function
  @cxx @implementation
  public consuming func readsThis() -> CInt { return value }
}
