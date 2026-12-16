// A cell parameter is passed `@in_guaranteed`, as the C++ referent's address.

// RUN: %target-swift-emit-silgen \
// RUN:   -module-name main \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_Lifetimes

import Cells

// int observe(int &a, int &b);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}observe{{.*}}"] [ossa] @$s4main7observeys5Int32Vs11MutableCellVyADG_AGtFTo : $@convention(c) (@in_guaranteed MutableCell<Int32>, @in_guaranteed MutableCell<Int32>) -> Int32 {
// CHECK:       bb0(%0 : $*MutableCell<Int32>, %1 : $*MutableCell<Int32>):
// CHECK:         mark_unresolved_non_copyable_value [no_consume_or_assign] %0
// CHECK:         mark_unresolved_non_copyable_value [no_consume_or_assign] %1
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main7observeys5Int32Vs11MutableCellVyADG_AGtFTo'
@cxx @implementation
public func observe(_ a: borrowing MutableCell<CInt>, _ b: borrowing MutableCell<CInt>)
    -> CInt {
  a.value = 1
  b.value = 2
  return a.value
}

// int readTwice(const int &a, int &b);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}readTwice{{.*}}"] [ossa] @$s4main9readTwiceys5Int32Vs4CellVyADG_s07MutableE0VyADGtFTo : $@convention(c) (@in_guaranteed Cell<Int32>, @in_guaranteed MutableCell<Int32>) -> Int32 {
@cxx @implementation
public func readTwice(_ a: borrowing Cell<CInt>,
                      _ b: borrowing MutableCell<CInt>) -> CInt {
  let x = a.value
  b.value = x &+ 99
  return a.value &+ x
}

// A non-trivial or move-only referent is neither copied nor destroyed.

// int readTracked(const Tracked &t);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}readTracked{{.*}}"] [ossa] @$s4main11readTrackedys5Int32Vs4CellVySo0C0VGFTo : $@convention(c) (@in_guaranteed Cell<Tracked>) -> Int32 {
// CHECK:       bb0(%0 : $*Cell<Tracked>):
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main11readTrackedys5Int32Vs4CellVySo0C0VGFTo'
@cxx @implementation
public func readTracked(_ t: borrowing Cell<Tracked>) -> CInt {
  return t.withUnsafePointer { $0.pointee.value }
}

// void bumpMoveOnly(MoveOnly &m);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}bumpMoveOnly{{.*}}"] [ossa] @$s4main12bumpMoveOnlyyys11MutableCellVySo0cD0VGFTo : $@convention(c) (@in_guaranteed MutableCell<MoveOnly>) -> () {
// CHECK:       bb0(%0 : $*MutableCell<MoveOnly>):
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main12bumpMoveOnlyyys11MutableCellVySo0cD0VGFTo'
@cxx @implementation
public func bumpMoveOnly(_ m: borrowing MutableCell<MoveOnly>) {
  m.withUnsafeMutablePointer { $0.pointee.value += 1 }
}

// Pointer slots.

// void reseatPtr(int *_Nullable &p, int *_Nullable to);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}reseatPtr{{.*}}"] [ossa] @$s4main9reseatPtryys11MutableCellVySpys5Int32VGSgG_AHtFTo : $@convention(c) (@in_guaranteed MutableCell<Optional<UnsafeMutablePointer<Int32>>>, Optional<UnsafeMutablePointer<Int32>>) -> () {
@cxx @implementation
public func reseatPtr(_ p: borrowing MutableCell<UnsafeMutablePointer<CInt>?>,
                      _ to: UnsafeMutablePointer<CInt>?) {
  p.value = to
}

// void reseatNode(Node *_Nonnull &p, Node *_Nonnull to);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}reseatNode{{.*}}"] [ossa] @$s4main10reseatNodeyys11MutableCellVySo0C0VG_AFtFTo : $@convention(c) (@in_guaranteed MutableCell<Node>, Node) -> () {
@unsafe @cxx @implementation
public func reseatNode(_ p: borrowing MutableCell<Node>, _ to: Node) {
  p.value = to
}

// A `__single` pointer is passed like a reference.

// int observeSingle(int *__single _Nonnull a, int *__single _Nonnull b);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}observeSingle{{.*}}"] [ossa] @$s4main13observeSingleys5Int32Vs11MutableCellVyADG_AGtFTo : $@convention(c) (@in_guaranteed MutableCell<Int32>, @in_guaranteed MutableCell<Int32>) -> Int32 {
// CHECK:       bb0(%0 : $*MutableCell<Int32>, %1 : $*MutableCell<Int32>):
// CHECK:         mark_unresolved_non_copyable_value [no_consume_or_assign] %0
// CHECK:         mark_unresolved_non_copyable_value [no_consume_or_assign] %1
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main13observeSingleys5Int32Vs11MutableCellVyADG_AGtFTo'
@cxx @implementation
public func observeSingle(_ a: borrowing MutableCell<CInt>,
                          _ b: borrowing MutableCell<CInt>) -> CInt {
  a.value = 1
  b.value = 2
  return a.value
}

// int readTwiceSingle(const int *__single _Nonnull a,
//                     int *__single _Nonnull b);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}readTwiceSingle{{.*}}"] [ossa] @$s4main15readTwiceSingleys5Int32Vs4CellVyADG_s07MutableF0VyADGtFTo : $@convention(c) (@in_guaranteed Cell<Int32>, @in_guaranteed MutableCell<Int32>) -> Int32 {
@cxx @implementation
public func readTwiceSingle(_ a: borrowing Cell<CInt>,
                            _ b: borrowing MutableCell<CInt>) -> CInt {
  let x = a.value
  b.value = x &+ 99
  return a.value &+ x
}

// void bumpTrackedSingle(Tracked *__single _Nonnull t);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}bumpTrackedSingle{{.*}}"] [ossa] @$s4main17bumpTrackedSingleyys11MutableCellVySo0C0VGFTo : $@convention(c) (@in_guaranteed MutableCell<Tracked>) -> () {
// CHECK:       bb0(%0 : $*MutableCell<Tracked>):
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main17bumpTrackedSingleyys11MutableCellVySo0C0VGFTo'
@cxx @implementation
public func bumpTrackedSingle(_ t: borrowing MutableCell<Tracked>) {
  t.withUnsafeMutablePointer { $0.pointee.value += 1 }
}

// Methods and a namespace member: `self` keeps the C++ convention.

extension Counter {
  // static void reset(int &x);
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}reset{{.*}}"] [ossa] @$sSo7CounterV4mainE5resetyys11MutableCellVys5Int32VGFZTo : $@convention(c) (@in_guaranteed MutableCell<Int32>) -> () {
  @cxx @implementation
  public static func reset(_ x: borrowing MutableCell<CInt>) {
    x.value = 0
  }

  // void addTo(int &x) const;
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}addTo{{.*}}"] [ossa] @$sSo7CounterV4mainE5addToyys11MutableCellVys5Int32VGFTo : $@convention(cxx_method) (@in_guaranteed MutableCell<Int32>, @in_guaranteed Counter) -> () {
  @unsafe @cxx @implementation
  public func addTo(_ x: borrowing MutableCell<CInt>) {
    x.value += count
  }

  // void absorb(const int &x);
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}absorb{{.*}}"] [ossa] @$sSo7CounterV4mainE6absorbyys4CellVys5Int32VGFTo : $@convention(cxx_method) (@in_guaranteed Cell<Int32>, @inout Counter) -> () {
  @unsafe @cxx @implementation
  public mutating func absorb(_ x: borrowing Cell<CInt>) {
    count += x.value
  }

  // static void resetSingle(int *__single _Nonnull x);
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}resetSingle{{.*}}"] [ossa] @$sSo7CounterV4mainE11resetSingleyys11MutableCellVys5Int32VGFZTo : $@convention(c) (@in_guaranteed MutableCell<Int32>) -> () {
  @cxx @implementation
  public static func resetSingle(_ x: borrowing MutableCell<CInt>) {
    x.value = 0
  }

  // void addToSingle(int *__single _Nonnull x) const;
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}addToSingle{{.*}}"] [ossa] @$sSo7CounterV4mainE11addToSingleyys11MutableCellVys5Int32VGFTo : $@convention(cxx_method) (@in_guaranteed MutableCell<Int32>, @in_guaranteed Counter) -> () {
  @unsafe @cxx @implementation
  public func addToSingle(_ x: borrowing MutableCell<CInt>) {
    x.value += count
  }
}

extension ns {
  // void increment(int &x);
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}increment{{.*}}"] [ossa] @$sSo2nsO4mainE9incrementyys11MutableCellVys5Int32VGFZTo : $@convention(c) (@in_guaranteed MutableCell<Int32>) -> () {
  @cxx @implementation
  public static func increment(_ x: borrowing MutableCell<CInt>) {
    x.value += 1
  }
}

// bool operator==(const Vector &a, const Vector &b);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}"] [ossa] @$s4main2eeoiySbs4CellVySo6VectorVG_AGtFTo : $@convention(c) (@in_guaranteed Cell<Vector>, @in_guaranteed Cell<Vector>) -> Bool {
@cxx @implementation
public func == (a: borrowing Cell<Vector>, b: borrowing Cell<Vector>)
    -> Bool {
  return a.value.x == b.value.x && a.value.y == b.value.y
}

// A lifetimebound `const T &` has the dependence of the imported declaration.

// IntView viewInt(const int &x [[clang::lifetimebound]]);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}viewInt{{.*}}"] [ossa] @$s4main7viewIntySo0C4ViewVs4CellVys5Int32VGFTo : $@convention(c) (@in_guaranteed Cell<Int32>) -> @lifetime(borrow address_for_deps 0) @owned IntView {
@cxx @implementation
@_lifetime(borrow x)
public func viewInt(_ x: borrowing Cell<CInt>) -> IntView {
  let p = x.withUnsafePointer { $0 }
  return _overrideLifetime(IntView(value: p), borrowing: x)
}
