// A safe `@cxx @implementation` function in an extension of a C++ foreign
// reference type is a method with a Swift symbol. Its generated peer defines
// the method of the class and calls it with the object as `self`. No macro
// plugin is needed.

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

import ForeignReference


// The peer passes the object the method was called on, a pointer in C++, on
// as `self`.

extension Counter {
  // int Counter::sum(const int *p, int n) const;
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK7Counter3sumEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?sum@Counter@@QEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$sSo7CounterV4mainE3sumys5Int32Vs4SpanVys4CellVyAFGGF"({{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK: define {{.*}}swiftcc i32 @"$sSo7CounterV4mainE3sumys5Int32Vs4SpanVys4CellVyAFGGF"(ptr %0, i{{32|64}} %1, ptr {{.*}}swiftself {{.*}}%2)
  @cxx @implementation
  public func sum(_ p: Span<Cell<CInt>>) -> CInt { value }

  // void Counter::add(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}void @_ZN7Counter3addEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}void @"?add@Counter@@QEAAXPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc void @"$sSo7CounterV4mainE3addyys4SpanVys4CellVys5Int32VGGF"({{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK: define {{.*}}swiftcc void @"$sSo7CounterV4mainE3addyys4SpanVys4CellVys5Int32VGGF"(
  @cxx @implementation
  public func add(_ p: Span<Cell<CInt>>) { value += 1 }

  // Counter *Counter::retained(const int *p, int n);
  // CHECK-SYSV-LABEL: define {{.*}}ptr @_ZN7Counter8retainedEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}ptr @"?retained@Counter@@QEAAPEAU1@PEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: [[RESULT:%.*]] = call swiftcc ptr @"$sSo7CounterV4mainE8retainedyABs4SpanVys4CellVys5Int32VGGF"({{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK: ret ptr [[RESULT]]
  // CHECK: define {{.*}}swiftcc ptr @"$sSo7CounterV4mainE8retainedyABs4SpanVys4CellVys5Int32VGGF"(
  @cxx @implementation
  public func retained(_ p: Span<Cell<CInt>>) -> Counter { self }
}

// An immortal foreign reference type.

extension Singleton {
  // Singleton *Singleton::itself(const int *p, int n) const;
  // CHECK-SYSV-LABEL: define {{.*}}ptr @_ZNK9Singleton6itselfEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}ptr @"?itself@Singleton@@QEBAPEAU1@PEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: [[RESULT:%.*]] = call swiftcc ptr @"$sSo9SingletonV4mainE6itselfyABs4SpanVys4CellVys5Int32VGGF"({{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK: ret ptr [[RESULT]]
  // CHECK: define {{.*}}swiftcc ptr @"$sSo9SingletonV4mainE6itselfyABs4SpanVys4CellVys5Int32VGGF"(
  @cxx @implementation
  public func itself(_ p: Span<Cell<CInt>>) -> Singleton { self }
}

// A method of a base class, and a method of a derived class that calls it.
// The call reaches the safe function, not the method of the C++ class.

extension Base {
  // int Base::inherited(const int *p, int n) const;
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK4Base9inheritedEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?inherited@Base@@QEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$sSo4BaseV4mainE9inheritedys5Int32Vs4SpanVys4CellVyAFGGF"({{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK: define {{.*}}swiftcc i32 @"$sSo4BaseV4mainE9inheritedys5Int32Vs4SpanVys4CellVyAFGGF"(
  @cxx @implementation
  public func inherited(_ p: Span<Cell<CInt>>) -> CInt { value }
}

extension Derived {
  // int Derived::own(const int *p, int n) const;
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK7Derived3ownEPKii(ptr %0, ptr %1, i32 %2)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?own@Derived@@QEBAHPEBHH@Z"(ptr %0, ptr %1, i32 %2)
  // CHECK: call swiftcc i32 @"$sSo7DerivedV4mainE3ownys5Int32Vs4SpanVys4CellVyAFGGF"({{.*}}, ptr {{.*}}swiftself {{.*}}%0)
  // CHECK-LABEL: define {{.*}}swiftcc i32 @"$sSo7DerivedV4mainE3ownys5Int32Vs4SpanVys4CellVyAFGGF"(
  // CHECK: call swiftcc i32 @"$sSo4BaseV4mainE9inheritedys5Int32Vs4SpanVys4CellVyAFGGF"(
  // CHECK-NOT: {{Base9inheritedEPKii|[?]inherited@Base@@}}
  // CHECK: ret i32
  @cxx @implementation
  public func own(_ p: Span<Cell<CInt>>) -> CInt { inherited(p) }
}


// A Swift caller reaches the method directly, not through C++.

// CHECK-LABEL: define {{.*}}swiftcc i32 @"$s4main7callSumys5Int32VSo7CounterV_s4SpanVys4CellVyADGGtF"(
// CHECK: call swiftcc i32 @"$sSo7CounterV4mainE3sumys5Int32Vs4SpanVys4CellVyAFGGF"(
// CHECK-NOT: {{Counter3sumEPKii|[?]sum@Counter@@}}
// CHECK: ret i32
public func callSum(_ counter: Counter, _ span: Span<Cell<CInt>>) -> CInt {
  return counter.sum(span)
}
