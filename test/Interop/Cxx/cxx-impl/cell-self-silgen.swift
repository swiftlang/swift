// A `self` that is a `Ref` of a cell is the `this` pointer: passed directly
// and guaranteed, in the C++ method convention.

// RUN: %target-swift-emit-silgen \
// RUN:   -module-name main \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s

// REQUIRES: swift_feature_CxxImplementation

import CellSelf

extension Ref<MutableCell<Counter>> {
  // void Counter::bump(int by);
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}bump{{.*}}"] [ossa] @$ss3RefV4mains11MutableCellVySo7CounterVGRszlE4bumpyys5Int32VFTo : $@convention(cxx_method) (Int32, @guaranteed Ref<MutableCell<Counter>>) -> () {
  // CHECK:       bb0(%0 : $Int32, %1 : @guaranteed $Ref<MutableCell<Counter>>):
  // CHECK:         debug_value %1, let, name "self", argno 2
  // CHECK:       } // end sil function '$ss3RefV4mains11MutableCellVySo7CounterVGRszlE4bumpyys5Int32VFTo'
  @cxx @implementation
  public func bump(_ by: CInt) { value.value.count &+= by }

  // int Counter::which();
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}which{{.*}}"] [ossa] @$ss3RefV4mains11MutableCellVySo7CounterVGRszlE5whichs5Int32VyFTo : $@convention(cxx_method) (@guaranteed Ref<MutableCell<Counter>>) -> Int32 {
  // CHECK:       bb0(%0 : @guaranteed $Ref<MutableCell<Counter>>):
  @cxx @implementation
  public func which() -> CInt { 1 }
}

extension Ref<Cell<Counter>> {
  // int Counter::which() const;
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}which{{.*}}"] [ossa] @$ss3RefV4mains4CellVySo7CounterVGRszlE5whichs5Int32VyFTo : $@convention(cxx_method) (@guaranteed Ref<Cell<Counter>>) -> Int32 {
  // CHECK:       bb0(%0 : @guaranteed $Ref<Cell<Counter>>):
  @cxx @implementation
  public func which() -> CInt { 0 }

  // void Counter::addTwice(int &x) const;
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}addTwice{{.*}}"] [ossa] @$ss3RefV4mains4CellVySo7CounterVGRszlE8addTwiceyyABys07MutableC0Vys5Int32VGGFTo : $@convention(cxx_method) (@guaranteed Ref<MutableCell<Int32>>, @guaranteed Ref<Cell<Counter>>) -> () {
  // CHECK:       bb0(%0 : @guaranteed $Ref<MutableCell<Int32>>, %1 : @guaranteed $Ref<Cell<Counter>>):
  @cxx @implementation
  public func addTwice(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ value.value.count
    x.value.value = x.value.value &+ value.value.count
  }
}

extension Ref<Cell<Holder>> {
  // Triple Holder::spread(int k) const;
  // CHECK-LABEL: sil {{.*}}[asmname "{{.*}}spread{{.*}}"] [ossa] @$ss3RefV4mains4CellVySo6HolderVGRszlE6spreadySo6TripleVs5Int32VFTo : $@convention(cxx_method) (Int32, @guaranteed Ref<Cell<Holder>>) -> Triple {
  // CHECK:       bb0(%0 : $Int32, %1 : @guaranteed $Ref<Cell<Holder>>):
  @cxx @implementation
  public func spread(_ k: CInt) -> Triple {
    let v = CLongLong(value.value.value)
    return Triple(a: v, b: v &+ CLongLong(k), c: v &* CLongLong(k))
  }
}

// Swift calls the imported declarations, which keep their own types.
// CHECK-LABEL: sil [ossa] @$s4main11swiftCallerys5Int32VSo7CounterVzF : $@convention(thin) (@inout Counter) -> Int32 {
// CHECK:         function_ref @$sSo7CounterV4bumpyys5Int32VFTo : $@convention(cxx_method) (Int32, @inout Counter) -> ()
// CHECK:         function_ref @$sSo7CounterV5whichs5Int32VyFTo : $@convention(cxx_method) (@in_guaranteed Counter) -> Int32
// CHECK:       } // end sil function '$s4main11swiftCallerys5Int32VSo7CounterVzF'
public func swiftCaller(_ counter: inout Counter) -> CInt {
  counter.bump(CInt(2))
  return counter.which()
}

// CHECK-DAG: sil [asmname "{{.*}}bump{{.*}}"] @$sSo7CounterV4bumpyys5Int32VFTo : $@convention(cxx_method) (Int32, @inout Counter) -> ()
// CHECK-DAG: sil [asmname "{{.*}}which{{.*}}"] @$sSo7CounterV5whichs5Int32VyFTo : $@convention(cxx_method) (@in_guaranteed Counter) -> Int32
