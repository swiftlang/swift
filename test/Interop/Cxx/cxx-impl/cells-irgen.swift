// A cell parameter, a `Ref`, is the C++ reference's pointer or the `__single`
// pointer, and the body accesses the referent through it.

// RUN: %target-swift-emit-ir \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s --check-prefixes=CHECK,CHECK-%target-abi

// REQUIRES: swift_feature_CxxImplementation

// A debug stdlib doesn't inline writes to a cell.
// REQUIRES: optimized_stdlib

import Cells

// int observe(int &a, int &b);
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z7observeRiS_(ptr %0, ptr %1)
// CHECK-WIN-LABEL: define{{.*}} i32 @"?observe@@YAHAEAH0@Z"(ptr %0, ptr %1)
// CHECK:         [[A_REF:%.*]] = getelementptr inbounds{{.*}} %Ts3RefVys11MutableCellVys5Int32VGG, ptr
// CHECK-NEXT:    store ptr %0, ptr [[A_REF]]
// CHECK:         [[A:%.*]] = load ptr, ptr
// CHECK-NEXT:    [[A_VALUE:%.*]] = getelementptr inbounds{{.*}} %Ts5Int32V, ptr [[A]]
// CHECK-NEXT:    store i32 1, ptr [[A_VALUE]]
// CHECK:         [[B_REF:%.*]] = getelementptr inbounds{{.*}} %Ts3RefVys11MutableCellVys5Int32VGG, ptr
// CHECK-NEXT:    store ptr %1, ptr [[B_REF]]
// CHECK:         [[B:%.*]] = load ptr, ptr
// CHECK-NEXT:    [[B_VALUE:%.*]] = getelementptr inbounds{{.*}} %Ts5Int32V, ptr [[B]]
// CHECK-NEXT:    store i32 2, ptr [[B_VALUE]]
// CHECK:         [[A_REF_AGAIN:%.*]] = getelementptr inbounds{{.*}} %Ts3RefVys11MutableCellVys5Int32VGG, ptr
// CHECK-NEXT:    store ptr %0, ptr [[A_REF_AGAIN]]
// CHECK:         [[A_AGAIN:%.*]] = load ptr, ptr
// CHECK-NEXT:    [[A_AGAIN_VALUE:%.*]] = getelementptr inbounds{{.*}} %Ts5Int32V, ptr [[A_AGAIN]]
// CHECK-NEXT:    load i32, ptr [[A_AGAIN_VALUE]]
@cxx @implementation
public func observe(_ a: Ref<MutableCell<CInt>>, _ b: Ref<MutableCell<CInt>>)
    -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

// int readTwice(const int &a, int &b);
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z9readTwiceRKiRi(ptr %0, ptr %1)
// CHECK-WIN-LABEL: define{{.*}} i32 @"?readTwice@@YAHAEBHAEAH@Z"(ptr %0, ptr %1)
@cxx @implementation
public func readTwice(_ a: Ref<Cell<CInt>>,
                      _ b: Ref<MutableCell<CInt>>) -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

// int readTracked(const Tracked &t);
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z11readTrackedRK7Tracked(ptr %0)
// CHECK-WIN-LABEL: define{{.*}} i32 @"?readTracked@@YAHAEBUTracked@@@Z"(ptr %0)
@cxx @implementation
public func readTracked(_ t: Ref<Cell<Tracked>>) -> CInt {
  return t.value.withUnsafePointer { $0.pointee.value }
}

// void reseatNode(Node *_Nonnull &p, Node *_Nonnull to);
// CHECK-SYSV-LABEL: define{{.*}} void @_Z10reseatNodeRP4NodeS0_(ptr %0, ptr %1)
// CHECK-WIN-LABEL: define{{.*}} void @"?reseatNode@@YAXAEAPEAUNode@@PEAU1@@Z"(ptr %0, ptr %1)
@cxx @implementation
public func reseatNode(_ p: Ref<MutableCell<Node>>, _ to: Node) {
  p.value.value = to
}

// int observeSingle(int *__single _Nonnull a, int *__single _Nonnull b);
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z13observeSinglePiS_(ptr %0, ptr %1)
// CHECK-WIN-LABEL: define{{.*}} i32 @"?observeSingle@@YAHPEAH0@Z"(ptr %0, ptr %1)
// CHECK:         [[A_REF:%.*]] = getelementptr inbounds{{.*}} %Ts3RefVys11MutableCellVys5Int32VGG, ptr
// CHECK-NEXT:    store ptr %0, ptr [[A_REF]]
// CHECK:         [[A:%.*]] = load ptr, ptr
// CHECK-NEXT:    [[A_VALUE:%.*]] = getelementptr inbounds{{.*}} %Ts5Int32V, ptr [[A]]
// CHECK-NEXT:    store i32 1, ptr [[A_VALUE]]
// CHECK:         [[B_REF:%.*]] = getelementptr inbounds{{.*}} %Ts3RefVys11MutableCellVys5Int32VGG, ptr
// CHECK-NEXT:    store ptr %1, ptr [[B_REF]]
// CHECK:         [[B:%.*]] = load ptr, ptr
// CHECK-NEXT:    [[B_VALUE:%.*]] = getelementptr inbounds{{.*}} %Ts5Int32V, ptr [[B]]
// CHECK-NEXT:    store i32 2, ptr [[B_VALUE]]
// CHECK:         [[A_REF_AGAIN:%.*]] = getelementptr inbounds{{.*}} %Ts3RefVys11MutableCellVys5Int32VGG, ptr
// CHECK-NEXT:    store ptr %0, ptr [[A_REF_AGAIN]]
// CHECK:         [[A_AGAIN:%.*]] = load ptr, ptr
// CHECK-NEXT:    [[A_AGAIN_VALUE:%.*]] = getelementptr inbounds{{.*}} %Ts5Int32V, ptr [[A_AGAIN]]
// CHECK-NEXT:    load i32, ptr [[A_AGAIN_VALUE]]
@cxx @implementation
public func observeSingle(_ a: Ref<MutableCell<CInt>>,
                          _ b: Ref<MutableCell<CInt>>) -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

// int readTwiceSingle(const int *__single _Nonnull a,
//                     int *__single _Nonnull b);
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z15readTwiceSinglePKiPi(ptr %0, ptr %1)
// CHECK-WIN-LABEL: define{{.*}} i32 @"?readTwiceSingle@@YAHPEBHPEAH@Z"(ptr %0, ptr %1)
@cxx @implementation
public func readTwiceSingle(_ a: Ref<Cell<CInt>>,
                            _ b: Ref<MutableCell<CInt>>) -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

// int readNullableSingle(const int *__single _Nullable p);
// CHECK-SYSV-LABEL: define{{.*}} i32 @_Z18readNullableSinglePKi(ptr %0)
// CHECK-WIN-LABEL: define{{.*}} i32 @"?readNullableSingle@@YAHPEBH@Z"(ptr %0)
// CHECK:         icmp eq ptr %0, null
@cxx @implementation
public func readNullableSingle(_ p: Ref<Cell<CInt>>?) -> CInt {
  guard let p else { return -1 }
  return p.value.value
}

extension Counter {
  // void addTo(int &x) const;
  // CHECK-SYSV-LABEL: define{{.*}} void @_ZNK7Counter5addToERi(ptr %0, ptr %1)
  // CHECK-WIN-LABEL: define{{.*}} void @"?addTo@Counter@@QEBAXAEAH@Z"(ptr %0, ptr %1)
  @unsafe @cxx @implementation
  public func addTo(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += count
  }

  // void addToSingle(int *__single _Nonnull x) const;
  // CHECK-SYSV-LABEL: define{{.*}} void @_ZNK7Counter11addToSingleEPi(ptr %0, ptr %1)
  // CHECK-WIN-LABEL: define{{.*}} void @"?addToSingle@Counter@@QEBAXPEAH@Z"(ptr %0, ptr %1)
  @unsafe @cxx @implementation
  public func addToSingle(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += count
  }
}

extension ns {
  // void increment(int &x);
  // CHECK-SYSV-LABEL: define{{.*}} void @_ZN2ns9incrementERi(ptr %0)
  // CHECK-WIN-LABEL: define{{.*}} void @"?increment@ns@@YAXAEAH@Z"(ptr %0)
  @cxx @implementation
  public static func increment(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += 1
  }
}
