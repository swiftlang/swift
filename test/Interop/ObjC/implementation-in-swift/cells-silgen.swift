// A `Ref` of a cell is passed directly and guaranteed, and the thunks pass the
// caller's `Ref` on.

// RUN: %target-swift-emit-silgen \
// RUN:   -module-name main \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -import-objc-header %S/Inputs/cells.h \
// RUN:   %s | %FileCheck %s

import Foundation

@objc @implementation extension Counter {
  var value: CInt = 0

  override init() {
    super.init()
  }

  // The allocating initializer sends `initWithSeed:` through `objc_msgSend`.
  // CHECK-LABEL: sil shared [transparent] [serialized] [thunk] [ossa] @$sSo7CounterC4mainE4seedABs3RefVys11MutableCellVys5Int32VGG_tcfcTD : $@convention(method) (@owned Ref<MutableCell<Int32>>, @owned Counter) -> @owned Counter {
  // CHECK:       bb0(%0 : @owned $Ref<MutableCell<Int32>>, %1 : @owned $Counter):
  // CHECK-NEXT:    [[INIT:%.*]] = objc_method %1, #Counter.init!initializer.foreign : {{.*}}, $@convention(objc_method) (@guaranteed Ref<MutableCell<Int32>>, @owned Counter) -> @owned Counter
  // CHECK-NEXT:    apply [[INIT]](%0, %1)
  // CHECK:       } // end sil function '$sSo7CounterC4mainE4seedABs3RefVys11MutableCellVys5Int32VGG_tcfcTD'

  // CHECK-LABEL: sil private [thunk] [ossa] @$sSo7CounterC4mainE4seedABs3RefVys11MutableCellVys5Int32VGG_tcfcTo : $@convention(objc_method) (@guaranteed Ref<MutableCell<Int32>>, @owned Counter) -> @owned Counter {
  // CHECK:       bb0(%0 : @guaranteed $Ref<MutableCell<Int32>>, %1 : @owned $Counter):
  // CHECK-NEXT:    [[SEED:%.*]] = copy_value %0
  // CHECK-NEXT:    // function_ref Counter.init(seed:)
  // CHECK-NEXT:    [[FN:%.*]] = function_ref @$sSo7CounterC4mainE4seedABs3RefVys11MutableCellVys5Int32VGG_tcfc :
  // CHECK-NEXT:    apply [[FN]]([[SEED]], %1)
  // CHECK:       } // end sil function '$sSo7CounterC4mainE4seedABs3RefVys11MutableCellVys5Int32VGG_tcfcTo'
  init(seed: Ref<MutableCell<CInt>>) {
    seed.value.value = seed.value.value &+ 1
    value = seed.value.value
    super.init()
  }

  // CHECK-LABEL: sil hidden [ossa] @$sSo7CounterC4mainE8addTwice_1yys3RefVys11MutableCellVys5Int32VGG_AMtF : $@convention(method) (@guaranteed Ref<MutableCell<Int32>>, @guaranteed Ref<MutableCell<Int32>>, @guaranteed Counter) -> () {

  // CHECK-LABEL: sil private [thunk] [ossa] @$sSo7CounterC4mainE8addTwice_1yys3RefVys11MutableCellVys5Int32VGG_AMtFTo : $@convention(objc_method) (@guaranteed Ref<MutableCell<Int32>>, @guaranteed Ref<MutableCell<Int32>>, Counter) -> () {
  // CHECK:       bb0(%0 : @guaranteed $Ref<MutableCell<Int32>>, %1 : @guaranteed $Ref<MutableCell<Int32>>, %2 : @unowned $Counter):
  // CHECK-NEXT:    [[X:%.*]] = copy_value %0
  // CHECK-NEXT:    [[Y:%.*]] = copy_value %1
  // CHECK-NOT:     {{alloc_stack|copy_addr|load}}
  // CHECK:         [[FN:%.*]] = function_ref @$sSo7CounterC4mainE8addTwice_1yys3RefVys11MutableCellVys5Int32VGG_AMtF :
  // CHECK:       } // end sil function '$sSo7CounterC4mainE8addTwice_1yys3RefVys11MutableCellVys5Int32VGG_AMtFTo'
  func addTwice(_ x: Ref<MutableCell<CInt>>, y: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ y.value.value
    x.value.value = x.value.value &+ y.value.value
  }

  // CHECK-LABEL: sil private [thunk] [ossa] @$sSo7CounterC4mainE4copy4from2toys3RefVys4CellVys5Int32VGG_AHys07MutableG0VyALGGtFTo : $@convention(objc_method) (@guaranteed Ref<Cell<Int32>>, @guaranteed Ref<MutableCell<Int32>>, Counter) -> () {
  func copy(from src: Ref<Cell<CInt>>, to dst: Ref<MutableCell<CInt>>) {
    dst.value.value = src.value.value
  }

  func addValueTwice(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ value
  }

  // CHECK-LABEL: sil private [thunk] [ossa] @$sSo7CounterC4mainE9movePoint_2byys3RefVys11MutableCellVySo4Vec2VGG_s5Int32VtFTo : $@convention(objc_method) (@guaranteed Ref<MutableCell<Vec2>>, Int32, Counter) -> () {
  func movePoint(_ p: Ref<MutableCell<Vec2>>, by delta: CInt) {
    p.value.value.x = p.value.value.x &+ delta
  }

  // A `__single` pointer that may be null is an optional `Ref`.
  // CHECK-LABEL: sil private [thunk] [ossa] @$sSo7CounterC4mainE12readNullableys5Int32Vs3RefVys4CellVyAFGGSgFTo : $@convention(objc_method) (@guaranteed Optional<Ref<Cell<Int32>>>, Counter) -> Int32 {
  func readNullable(_ p: Ref<Cell<CInt>>?) -> CInt {
    guard let p else { return -1 }
    return p.value.value
  }

  func bumpNullable(_ p: Ref<MutableCell<CInt>>?) {
    if let p { p.value.value += 1 }
  }

  // CHECK-LABEL: sil private [thunk] [ossa] @$sSo7CounterC4mainE15addTwiceChecked_1yys3RefVys11MutableCellVys5Int32VGG_AMtKFTo : $@convention(objc_method) (@guaranteed Ref<MutableCell<Int32>>, @guaranteed Ref<MutableCell<Int32>>, Optional<AutoreleasingUnsafeMutablePointer<Optional<NSError>>>, Counter) -> ObjCBool {
  func addTwiceChecked(_ x: Ref<MutableCell<CInt>>,
                       y: Ref<MutableCell<CInt>>) throws {
    x.value.value = x.value.value &+ y.value.value
  }

  // CHECK-LABEL: sil private [thunk] [ossa] @$sSo7CounterC4mainE13classAddTwice_1yys3RefVys11MutableCellVys5Int32VGG_AMtFZTo : $@convention(objc_method) (@guaranteed Ref<MutableCell<Int32>>, @guaranteed Ref<MutableCell<Int32>>, @objc_metatype Counter.Type) -> () {
  class func classAddTwice(_ x: Ref<MutableCell<CInt>>,
                           y: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ y.value.value
  }
}

// void topAddTwice(int *__single x, int *__single y);
// CHECK-LABEL: sil hidden [thunk] [asmname "topAddTwice"] [ossa] @$s4main11topAddTwiceyys3RefVys11MutableCellVys5Int32VGG_AJtFTo : $@convention(c) (@guaranteed Ref<MutableCell<Int32>>, @guaranteed Ref<MutableCell<Int32>>) -> () {
@objc @implementation
func topAddTwice(_ x: Ref<MutableCell<CInt>>, _ y: Ref<MutableCell<CInt>>) {
  x.value.value = x.value.value &+ y.value.value
}
