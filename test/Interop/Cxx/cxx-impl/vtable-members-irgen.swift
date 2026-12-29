// Swift emits the vtable of a class whose key function it implements, and
// defines the implicit and instantiated functions the vtable names.

// RUN: %target-swift-emit-ir \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s

// REQUIRES: swift_feature_CxxImplementation

// The Microsoft ABI has no key functions, so C++ emits the vtables.
// UNSUPPORTED: OS=windows-msvc

import VtableMembers

// Uses the class before its vtable is emitted.
public func callsUsed(_ object: UnsafePointer<UsedAssignment>) -> Int32 {
  return object.pointee.used()
}

extension ImplicitDestructor {
  // CHECK-LABEL: define{{.*}} i32 @_ZNK18ImplicitDestructor11implicitKeyEv(
  // CHECK: define linkonce_odr{{.*}} @_ZN18ImplicitDestructorD{{[12]}}Ev(
  // CHECK: define linkonce_odr{{.*}} @_ZN18ImplicitDestructorD0Ev(
  @unsafe @cxx @implementation
  public func implicitKey() -> Int32 { return 1 }
}

extension DefaultedDestructor {
  // CHECK-LABEL: define{{.*}} i32 @_ZNK19DefaultedDestructor12defaultedKeyEv(
  // CHECK: define linkonce_odr{{.*}} @_ZN19DefaultedDestructorD{{[12]}}Ev(
  // CHECK: define linkonce_odr{{.*}} @_ZN19DefaultedDestructorD0Ev(
  @unsafe @cxx @implementation
  public func defaultedKey() -> Int32 { return 2 }
}

extension ReferenceType {
  // CHECK-LABEL: define{{.*}} i32 @_ZNK13ReferenceType12referenceKeyEv(
  // CHECK: define linkonce_odr{{.*}} @_ZN13ReferenceTypeD{{[12]}}Ev(
  // CHECK: define linkonce_odr{{.*}} @_ZN13ReferenceTypeD0Ev(
  @cxx @implementation
  public func referenceKey() -> Int32 { return 3 }
}

extension TemplateDerived {
  // CHECK-LABEL: define{{.*}} i32 @_ZNK15TemplateDerived11templateKeyEv(
  // CHECK: define linkonce_odr{{.*}} i32 @_ZNK12TemplateBaseIiE9inheritedEv(
  @unsafe @cxx @implementation
  public func templateKey() -> Int32 { return 4 }
}

extension InlineCalls {
  // CHECK-LABEL: define{{.*}} i32 @_ZNK11InlineCalls9inlineKeyEv(
  // CHECK: define linkonce_odr{{.*}} i32 @_ZNK11InlineCalls5callsEv(
  @unsafe @cxx @implementation
  public func inlineKey() -> Int32 { return 5 }
}

extension VirtualBaseDerived {
  // CHECK-LABEL: define{{.*}} i32 @_ZNK18VirtualBaseDerived14virtualBaseKeyEv(
  // CHECK: define linkonce_odr{{.*}} @_ZNK15VirtualBaseUserIiE10overriddenEv(
  @unsafe @cxx @implementation
  public func virtualBaseKey() -> Int32 { return 6 }
}

extension DefaultedAssignment {
  // CHECK-LABEL: define{{.*}} i32 @_ZNK19DefaultedAssignment13assignmentKeyEv(
  // CHECK: define linkonce_odr{{.*}} ptr @_ZN19DefaultedAssignmentaSERKS_(
  @unsafe @cxx @implementation
  public func assignmentKey() -> Int32 { return 7 }
}

extension UsedAssignment {
  // CHECK-LABEL: define{{.*}} i32 @_ZNK14UsedAssignment7usedKeyEv(
  // CHECK: define linkonce_odr{{.*}} ptr @_ZN14UsedAssignmentaSERKS_(
  @unsafe @cxx @implementation
  public func usedKey() -> Int32 { return 8 }
}

// What the functions above call.
// CHECK-DAG: define linkonce_odr{{.*}} i32 @_Z5twicei(
// CHECK-DAG: define linkonce_odr{{.*}} i32 @_Z6addOneIiET_S0_(
// CHECK-DAG: define linkonce_odr{{.*}} ptr @_ZN10AssignableIsEaSERKS0_(
// CHECK-DAG: define linkonce_odr{{.*}} ptr @_ZN10AssignableIcEaSERKS0_(
