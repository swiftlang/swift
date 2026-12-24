// A cell parameter is a `Ref`, passed directly and guaranteed: it is the C++
// referent's address, borrowed from the caller.

// RUN: %target-swift-emit-silgen \
// RUN:   -module-name main \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_Lifetimes

import Cells

// int observe(int &a, int &b);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}observe{{.*}}"] [ossa] @$s4main7observeys5Int32Vs3RefVys11MutableCellVyADGG_AJtFTo : $@convention(c) (@guaranteed Ref<MutableCell<Int32>>, @guaranteed Ref<MutableCell<Int32>>) -> Int32 {
// CHECK:       bb0(%0 : @guaranteed $Ref<MutableCell<Int32>>, %1 : @guaranteed $Ref<MutableCell<Int32>>):
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main7observeys5Int32Vs3RefVys11MutableCellVyADGG_AJtFTo'
@cxx @implementation
public func observe(_ a: Ref<MutableCell<CInt>>, _ b: Ref<MutableCell<CInt>>)
    -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

// int readTwice(const int &a, int &b);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}readTwice{{.*}}"] [ossa] @$s4main9readTwiceys5Int32Vs3RefVys4CellVyADGG_AFys07MutableF0VyADGGtFTo : $@convention(c) (@guaranteed Ref<Cell<Int32>>, @guaranteed Ref<MutableCell<Int32>>) -> Int32 {
@cxx @implementation
public func readTwice(_ a: Ref<Cell<CInt>>,
                      _ b: Ref<MutableCell<CInt>>) -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

// A non-trivial or move-only referent is neither copied nor destroyed.

// int readTracked(const Tracked &t);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}readTracked{{.*}}"] [ossa] @$s4main11readTrackedys5Int32Vs3RefVys4CellVySo0C0VGGFTo : $@convention(c) (@guaranteed Ref<Cell<Tracked>>) -> Int32 {
// CHECK:       bb0(%0 : @guaranteed $Ref<Cell<Tracked>>):
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main11readTrackedys5Int32Vs3RefVys4CellVySo0C0VGGFTo'
@cxx @implementation
public func readTracked(_ t: Ref<Cell<Tracked>>) -> CInt {
  return t.value.withUnsafePointer { $0.pointee.value }
}

// int readTrackedRvalue(const Tracked &&t);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}readTrackedRvalue{{.*}}"] [ossa] @$s4main17readTrackedRvalue{{.*}}FTo : $@convention(c) (@guaranteed Ref<Cell<Tracked>>) -> Int32 {
// CHECK:       bb0(%0 : @guaranteed $Ref<Cell<Tracked>>):
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main17readTrackedRvalue{{.*}}FTo'
@cxx @implementation
public func readTrackedRvalue(consuming t: Ref<Cell<Tracked>>) -> CInt {
  return t.value.withUnsafePointer { $0.pointee.value }
}

// void bumpMoveOnly(MoveOnly &m);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}bumpMoveOnly{{.*}}"] [ossa] @$s4main12bumpMoveOnlyyys3RefVys11MutableCellVySo0cD0VGGFTo : $@convention(c) (@guaranteed Ref<MutableCell<MoveOnly>>) -> () {
// CHECK:       bb0(%0 : @guaranteed $Ref<MutableCell<MoveOnly>>):
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main12bumpMoveOnlyyys3RefVys11MutableCellVySo0cD0VGGFTo'
@cxx @implementation
public func bumpMoveOnly(_ m: Ref<MutableCell<MoveOnly>>) {
  m.value.withUnsafeMutablePointer { $0.pointee.value += 1 }
}

// Pointer slots.

// void reseatPtr(int *_Nullable &p, int *_Nullable to);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}reseatPtr{{.*}}"] [ossa] @$s4main9reseatPtryys3RefVys11MutableCellVySpys5Int32VGSgGG_AJtFTo : $@convention(c) (@guaranteed Ref<MutableCell<Optional<UnsafeMutablePointer<Int32>>>>, Optional<UnsafeMutablePointer<Int32>>) -> () {
@cxx @implementation
public func reseatPtr(_ p: Ref<MutableCell<UnsafeMutablePointer<CInt>?>>,
                      _ to: UnsafeMutablePointer<CInt>?) {
  p.value.value = to
}

// void reseatNode(Node *_Nonnull &p, Node *_Nonnull to);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}reseatNode{{.*}}"] [ossa] @$s4main10reseatNodeyys3RefVys11MutableCellVySo0C0VGG_AHtFTo : $@convention(c) (@guaranteed Ref<MutableCell<Node>>, Node) -> () {
@cxx @implementation
public func reseatNode(_ p: Ref<MutableCell<Node>>, _ to: Node) {
  p.value.value = to
}

// A `__single` pointer is passed like a reference.

// int observeSingle(int *__single _Nonnull a, int *__single _Nonnull b);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}observeSingle{{.*}}"] [ossa] @$s4main13observeSingleys5Int32Vs3RefVys11MutableCellVyADGG_AJtFTo : $@convention(c) (@guaranteed Ref<MutableCell<Int32>>, @guaranteed Ref<MutableCell<Int32>>) -> Int32 {
// CHECK:       bb0(%0 : @guaranteed $Ref<MutableCell<Int32>>, %1 : @guaranteed $Ref<MutableCell<Int32>>):
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main13observeSingleys5Int32Vs3RefVys11MutableCellVyADGG_AJtFTo'
@cxx @implementation
public func observeSingle(_ a: Ref<MutableCell<CInt>>,
                          _ b: Ref<MutableCell<CInt>>) -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

// int readTwiceSingle(const int *__single _Nonnull a,
//                     int *__single _Nonnull b);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}readTwiceSingle{{.*}}"] [ossa] @$s4main15readTwiceSingleys5Int32Vs3RefVys4CellVyADGG_AFys07MutableG0VyADGGtFTo : $@convention(c) (@guaranteed Ref<Cell<Int32>>, @guaranteed Ref<MutableCell<Int32>>) -> Int32 {
@cxx @implementation
public func readTwiceSingle(_ a: Ref<Cell<CInt>>,
                            _ b: Ref<MutableCell<CInt>>) -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

// void bumpTrackedSingle(Tracked *__single _Nonnull t);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}bumpTrackedSingle{{.*}}"] [ossa] @$s4main17bumpTrackedSingleyys3RefVys11MutableCellVySo0C0VGGFTo : $@convention(c) (@guaranteed Ref<MutableCell<Tracked>>) -> () {
// CHECK:       bb0(%0 : @guaranteed $Ref<MutableCell<Tracked>>):
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main17bumpTrackedSingleyys3RefVys11MutableCellVySo0C0VGGFTo'
@cxx @implementation
public func bumpTrackedSingle(_ t: Ref<MutableCell<Tracked>>) {
  t.value.withUnsafeMutablePointer { $0.pointee.value += 1 }
}

// A `__single` pointer that may be null is an optional `Ref`.

// int readNullableSingle(const int *__single _Nullable p);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}readNullableSingle{{.*}}"] [ossa] @$s4main18readNullableSingleys5Int32Vs3RefVys4CellVyADGGSgFTo : $@convention(c) (@guaranteed Optional<Ref<Cell<Int32>>>) -> Int32 {
@cxx @implementation
public func readNullableSingle(_ p: Ref<Cell<CInt>>?) -> CInt {
  guard let p else { return -1 }
  return p.value.value
}

// void bumpNullableSingle(int *__single _Nullable p);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}bumpNullableSingle{{.*}}"] [ossa] @$s4main18bumpNullableSingleyys3RefVys11MutableCellVys5Int32VGGSgFTo : $@convention(c) (@guaranteed Optional<Ref<MutableCell<Int32>>>) -> () {
@cxx @implementation
public func bumpNullableSingle(_ p: Ref<MutableCell<CInt>>?) {
  if let p { p.value.value += 1 }
}

// A `Ref` is passed directly whatever its ownership.

// int borrowingRef(const int &x);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}borrowingRef{{.*}}"] [ossa] @$s4main12borrowingRefys5Int32Vs0C0Vys4CellVyADGGFTo : $@convention(c) (@guaranteed Ref<Cell<Int32>>) -> Int32 {
@cxx @implementation
public func borrowingRef(_ x: borrowing Ref<Cell<CInt>>) -> CInt {
  return x.value.value
}

// void consumingRef(int &x);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}consumingRef{{.*}}"] [ossa] @$s4main12consumingRefyys0C0Vys11MutableCellVys5Int32VGGnFTo : $@convention(c) (@owned Ref<MutableCell<Int32>>) -> () {
@cxx @implementation
public func consumingRef(_ x: consuming Ref<MutableCell<CInt>>) {
  x.value.value += 1
}

// Methods and a namespace member: `self` keeps the C++ convention.

extension Counter {
  // static void reset(int &x);
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}reset{{.*}}"] [ossa] @$sSo7CounterV4mainE5resetyys3RefVys11MutableCellVys5Int32VGGFZTo : $@convention(c) (@guaranteed Ref<MutableCell<Int32>>) -> () {
  @cxx @implementation
  public static func reset(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = 0
  }

  // void addTo(int &x) const;
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}addTo{{.*}}"] [ossa] @$sSo7CounterV4mainE5addToyys3RefVys11MutableCellVys5Int32VGGFTo : $@convention(cxx_method) (@guaranteed Ref<MutableCell<Int32>>, @in_guaranteed Counter) -> () {
  @unsafe @cxx @implementation
  public func addTo(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += count
  }

  // void absorb(const int &x);
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}absorb{{.*}}"] [ossa] @$sSo7CounterV4mainE6absorbyys3RefVys4CellVys5Int32VGGFTo : $@convention(cxx_method) (@guaranteed Ref<Cell<Int32>>, @inout Counter) -> () {
  @unsafe @cxx @implementation
  public mutating func absorb(_ x: Ref<Cell<CInt>>) {
    count += x.value.value
  }

  // static void resetSingle(int *__single _Nonnull x);
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}resetSingle{{.*}}"] [ossa] @$sSo7CounterV4mainE11resetSingleyys3RefVys11MutableCellVys5Int32VGGFZTo : $@convention(c) (@guaranteed Ref<MutableCell<Int32>>) -> () {
  @cxx @implementation
  public static func resetSingle(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = 0
  }

  // void addToSingle(int *__single _Nonnull x) const;
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}addToSingle{{.*}}"] [ossa] @$sSo7CounterV4mainE11addToSingleyys3RefVys11MutableCellVys5Int32VGGFTo : $@convention(cxx_method) (@guaranteed Ref<MutableCell<Int32>>, @in_guaranteed Counter) -> () {
  @unsafe @cxx @implementation
  public func addToSingle(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += count
  }
}

extension ns {
  // void increment(int &x);
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}increment{{.*}}"] [ossa] @$sSo2nsO4mainE9incrementyys3RefVys11MutableCellVys5Int32VGGFZTo : $@convention(c) (@guaranteed Ref<MutableCell<Int32>>) -> () {
  @cxx @implementation
  public static func increment(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += 1
  }
}

// bool operator==(const Vector &a, const Vector &b);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}"] [ossa] @$s4main2eeoiySbs3RefVys4CellVySo6VectorVGG_AJtFTo : $@convention(c) (@guaranteed Ref<Cell<Vector>>, @guaranteed Ref<Cell<Vector>>) -> Bool {
@cxx @implementation
public func == (a: Ref<Cell<Vector>>, b: Ref<Cell<Vector>>)
    -> Bool {
  return a.value.value.x == b.value.value.x &&
         a.value.value.y == b.value.value.y
}

// A lifetimebound `const T &` has the dependence of the imported declaration.

// IntView viewInt(const int &x [[clang::lifetimebound]]);
// CHECK-LABEL: sil {{.*}}[asmname "{{.*}}viewInt{{.*}}"] [ossa] @$s4main7viewIntySo0C4ViewVs3RefVys4CellVys5Int32VGGFTo : $@convention(c) (@guaranteed Ref<Cell<Int32>>) -> @lifetime(borrow 0) @owned IntView {
@cxx @implementation
@_lifetime(borrow x)
public func viewInt(_ x: Ref<Cell<CInt>>) -> IntView {
  let p = x.value.withUnsafePointer { $0 }
  return _overrideLifetime(IntView(value: p), copying: x)
}
