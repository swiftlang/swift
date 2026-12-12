// A cell parameter of an `@objc @implementation` is passed `@in_guaranteed`,
// as the `__single` pointer of the Objective-C declaration. The thunks pass the
// caller's object to the native function; they don't copy it, also with opaque
// values, where the cell is an object instead of an address.

// RUN: %target-swift-emit-silgen \
// RUN:   -module-name main \
// RUN:   -import-objc-header %S/Inputs/cells.h \
// RUN:   %s | %FileCheck %s
// RUN: %target-swift-emit-silgen -enable-sil-opaque-values \
// RUN:   -module-name main \
// RUN:   -import-objc-header %S/Inputs/cells.h \
// RUN:   %s | %FileCheck --check-prefix=OPAQUE %s

import Foundation

@objc @implementation extension Counter {
  var value: CInt = 0

  override init() {
    super.init()
  }

  // CHECK-LABEL: sil hidden [ossa] @$sSo7CounterC4mainE4seedABs11MutableCellVys5Int32VGh_tcfC : $@convention(method) (@in_guaranteed MutableCell<Int32>, @thick Counter.Type) -> @owned Counter {
  // CHECK-LABEL: sil shared [transparent] [serialized] [thunk] [ossa] @$sSo7CounterC4mainE4seedABs11MutableCellVys5Int32VGh_tcfcTD : $@convention(method) (@in_guaranteed MutableCell<Int32>, @owned Counter) -> @owned Counter {
  // CHECK:       bb0(%0 : $*MutableCell<Int32>, %1 : @owned $Counter):
  // CHECK-NOT:     copy_addr
  // CHECK:         [[INIT:%.*]] = objc_method %1, #Counter.init!initializer.foreign
  // CHECK-NOT:     copy_addr
  // CHECK:         apply [[INIT]](%0, %1)
  // CHECK-NOT:     copy_addr
  // CHECK:       } // end sil function '$sSo7CounterC4mainE4seedABs11MutableCellVys5Int32VGh_tcfcTD'
  // OPAQUE-LABEL: sil {{.*}} @$sSo7CounterC4mainE4seedABs11MutableCellVys5Int32VGh_tcfcTD : $@convention(method) (@in_guaranteed MutableCell<Int32>, @owned Counter) -> @owned Counter {
  // OPAQUE:       bb0(%0 : @guaranteed $MutableCell<Int32>, %1 : @owned $Counter):
  // OPAQUE-NOT:     copy_value %0
  // OPAQUE:         [[INIT:%.*]] = objc_method %1, #Counter.init!initializer.foreign
  // OPAQUE-NEXT:    apply [[INIT]](%0, %1)
  // OPAQUE:       } // end sil function '$sSo7CounterC4mainE4seedABs11MutableCellVys5Int32VGh_tcfcTD'
  init(seed: borrowing MutableCell<CInt>) {
    seed.value = seed.value &+ 1
    value = seed.value
    super.init()
  }

  // CHECK-LABEL: sil hidden [ossa] @$sSo7CounterC4mainE8addTwice_1yys11MutableCellVys5Int32VG_AJtF : $@convention(method) (@in_guaranteed MutableCell<Int32>, @in_guaranteed MutableCell<Int32>, @guaranteed Counter) -> () {
  // CHECK:       bb0(%0 : $*MutableCell<Int32>, %1 : $*MutableCell<Int32>, %2 : @guaranteed $Counter):
  // CHECK:         mark_unresolved_non_copyable_value [no_consume_or_assign] %0
  // CHECK:         mark_unresolved_non_copyable_value [no_consume_or_assign] %1
  // CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
  // CHECK:       } // end sil function '$sSo7CounterC4mainE8addTwice_1yys11MutableCellVys5Int32VG_AJtF'

  // CHECK-LABEL: sil private [thunk] [ossa] @$sSo7CounterC4mainE8addTwice_1yys11MutableCellVys5Int32VG_AJtFTo : $@convention(objc_method) (@in_guaranteed MutableCell<Int32>, @in_guaranteed MutableCell<Int32>, Counter) -> () {
  // CHECK:       bb0(%0 : $*MutableCell<Int32>, %1 : $*MutableCell<Int32>, %2 : @unowned $Counter):
  // CHECK-NOT:     copy_addr
  // CHECK:         [[FN:%.*]] = function_ref @$sSo7CounterC4mainE8addTwice_1yys11MutableCellVys5Int32VG_AJtF
  // CHECK-NEXT:    apply [[FN]](%0, %1, {{%.*}})
  // CHECK-NOT:     copy_addr
  // CHECK:       } // end sil function '$sSo7CounterC4mainE8addTwice_1yys11MutableCellVys5Int32VG_AJtFTo'
  // OPAQUE-LABEL: sil {{.*}} @$sSo7CounterC4mainE8addTwice_1yys11MutableCellVys5Int32VG_AJtFTo : $@convention(objc_method) (@in_guaranteed MutableCell<Int32>, @in_guaranteed MutableCell<Int32>, Counter) -> () {
  // OPAQUE:       bb0(%0 : @guaranteed $MutableCell<Int32>, %1 : @guaranteed $MutableCell<Int32>, %2 : @unowned $Counter):
  // OPAQUE-NOT:     copy_value {{%0|%1}}
  // OPAQUE:         [[FN:%.*]] = function_ref @$sSo7CounterC4mainE8addTwice_1yys11MutableCellVys5Int32VG_AJtF
  // OPAQUE-NEXT:    apply [[FN]](%0, %1, {{%.*}})
  // OPAQUE:       } // end sil function '$sSo7CounterC4mainE8addTwice_1yys11MutableCellVys5Int32VG_AJtFTo'
  func addTwice(_ x: borrowing MutableCell<CInt>,
                y: borrowing MutableCell<CInt>) {
    x.value = x.value &+ y.value
    x.value = x.value &+ y.value
  }

  func copy(from src: borrowing Cell<CInt>,
            to dst: borrowing MutableCell<CInt>) {
    dst.value = src.value
  }

  func addValueTwice(_ x: borrowing MutableCell<CInt>) {
    x.value = x.value &+ value
    x.value = x.value &+ value
  }

  func movePoint(_ p: borrowing MutableCell<Vec2>, by delta: CInt) {
    p.value.x = p.value.x &+ delta
  }

  func addTwiceChecked(_ x: borrowing MutableCell<CInt>,
                       y: borrowing MutableCell<CInt>) throws {
    x.value = x.value &+ y.value
  }

  class func classAddTwice(_ x: borrowing MutableCell<CInt>,
                           y: borrowing MutableCell<CInt>) {
    x.value = x.value &+ y.value
  }
}

@objc @implementation
func topAddTwice(_ x: borrowing MutableCell<CInt>,
                 _ y: borrowing MutableCell<CInt>) {
  x.value = x.value &+ y.value
}
