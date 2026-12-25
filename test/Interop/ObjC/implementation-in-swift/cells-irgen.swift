// A `Ref` of a cell is encoded as the `__single` pointer it spells, and the
// Objective-C entry point passes the caller's pointer on.

// RUN: %target-swift-emit-ir \
// RUN:   -module-name main \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -import-objc-header %S/Inputs/cells.h \
// RUN:   %s | %FileCheck %s

import Foundation

// CHECK-LABEL: @_CLASS_METHODS_Counter = internal constant
// CHECK-SAME:    { ptr @"\01L_selector_data(classAddTwice:y:)", ptr @".str.{{[0-9]+}}.v{{[0-9]+}}@0:{{[0-9]+}}^i{{[0-9]+}}^i{{[0-9]+}}", ptr @"$sSo7CounterC4mainE13classAddTwice_1yys3RefVys11MutableCellVys5Int32VGG_AMtFZTo" }

// CHECK-LABEL: @_INSTANCE_METHODS_Counter = internal constant
// CHECK-SAME:    { ptr @"\01L_selector_data(initWithSeed:)", ptr @".str.{{[0-9]+}}.@{{[0-9]+}}@0:{{[0-9]+}}^i{{[0-9]+}}", ptr @"$sSo7CounterC4mainE4seedABs3RefVys11MutableCellVys5Int32VGG_tcfcTo" }
// CHECK-SAME:    { ptr @"\01L_selector_data(addTwice:y:)", ptr @".str.{{[0-9]+}}.v{{[0-9]+}}@0:{{[0-9]+}}^i{{[0-9]+}}^i{{[0-9]+}}", ptr @"$sSo7CounterC4mainE8addTwice_1yys3RefVys11MutableCellVys5Int32VGG_AMtFTo" }
// CHECK-SAME:    { ptr @"\01L_selector_data(copyFrom:to:)", ptr @".str.{{[0-9]+}}.v{{[0-9]+}}@0:{{[0-9]+}}r^i{{[0-9]+}}^i{{[0-9]+}}", ptr @"$sSo7CounterC4mainE4copy4from2toys3RefVys4CellVys5Int32VGG_AHys07MutableG0VyALGGtFTo" }
// CHECK-SAME:    { ptr @"\01L_selector_data(movePoint:by:)", ptr @".str.{{[0-9]+}}.v{{[0-9]+}}@0:{{[0-9]+}}^{Vec2=ii}{{[0-9]+}}i{{[0-9]+}}", ptr @"$sSo7CounterC4mainE9movePoint_2byys3RefVys11MutableCellVySo4Vec2VGG_s5Int32VtFTo" }
// CHECK-SAME:    { ptr @"\01L_selector_data(readNullable:)", ptr @".str.{{[0-9]+}}.i{{[0-9]+}}@0:{{[0-9]+}}r^i{{[0-9]+}}", ptr @"$sSo7CounterC4mainE12readNullableys5Int32Vs3RefVys4CellVyAFGGSgFTo" }
// CHECK-SAME:    { ptr @"\01L_selector_data(addTwiceChecked:y:error:)", ptr @".str.{{[0-9]+}}.{{[Bc]}}{{[0-9]+}}@0:{{[0-9]+}}^i{{[0-9]+}}^i{{[0-9]+}}^@{{[0-9]+}}", ptr @"$sSo7CounterC4mainE15addTwiceChecked_1yys3RefVys11MutableCellVys5Int32VGG_AMtKFTo" }

@objc @implementation extension Counter {
  var value: CInt = 0

  override init() {
    super.init()
  }

  init(seed: Ref<MutableCell<CInt>>) {
    seed.value.value = seed.value.value &+ 1
    value = seed.value.value
    super.init()
  }

  // CHECK-LABEL: define internal void @"$sSo7CounterC4mainE8addTwice_1yys3RefVys11MutableCellVys5Int32VGG_AMtFTo"(ptr %0, ptr %1, ptr %2, ptr %3)
  // CHECK:         call swiftcc void @"$sSo7CounterC4mainE8addTwice_1yys3RefVys11MutableCellVys5Int32VGG_AMtF"(ptr %2, ptr %3, ptr swiftself %0)
  func addTwice(_ x: Ref<MutableCell<CInt>>, y: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ y.value.value
    x.value.value = x.value.value &+ y.value.value
  }

  func copy(from src: Ref<Cell<CInt>>, to dst: Ref<MutableCell<CInt>>) {
    dst.value.value = src.value.value
  }

  func addValueTwice(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ value
  }

  func movePoint(_ p: Ref<MutableCell<Vec2>>, by delta: CInt) {
    p.value.value.x = p.value.value.x &+ delta
  }

  // CHECK-LABEL: define internal i32 @"$sSo7CounterC4mainE12readNullableys5Int32Vs3RefVys4CellVyAFGGSgFTo"(ptr %0, ptr %1, ptr %2)
  // CHECK:         call swiftcc i32 @"$sSo7CounterC4mainE12readNullableys5Int32Vs3RefVys4CellVyAFGGSgF"(ptr %2, ptr swiftself %0)
  func readNullable(_ p: Ref<Cell<CInt>>?) -> CInt {
    guard let p else { return -1 }
    return p.value.value
  }

  func bumpNullable(_ p: Ref<MutableCell<CInt>>?) {
    if let p { p.value.value += 1 }
  }

  func addTwiceChecked(_ x: Ref<MutableCell<CInt>>,
                       y: Ref<MutableCell<CInt>>) throws {
    x.value.value = x.value.value &+ y.value.value
  }

  class func classAddTwice(_ x: Ref<MutableCell<CInt>>,
                           y: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ y.value.value
  }
}

// void topAddTwice(int *__single x, int *__single y);
// CHECK-LABEL: define hidden void @topAddTwice(ptr %0, ptr %1)
// CHECK:         call swiftcc void @"$s4main11topAddTwiceyys3RefVys11MutableCellVys5Int32VGG_AJtF"(ptr %0, ptr %1)
@objc @implementation
func topAddTwice(_ x: Ref<MutableCell<CInt>>, _ y: Ref<MutableCell<CInt>>) {
  x.value.value = x.value.value &+ y.value.value
}
