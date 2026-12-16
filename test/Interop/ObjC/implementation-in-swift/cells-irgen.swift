// A cell parameter of an `@objc @implementation` is the `__single` pointer:
// the Objective-C type encoding of the method is the one of the pointer, `T *`
// for a `MutableCell<T>` and `const T *` for a `Cell<T>`.

// RUN: %target-swift-emit-ir \
// RUN:   -module-name main \
// RUN:   -import-objc-header %S/Inputs/cells.h \
// RUN:   %s | %FileCheck %s

import Foundation

// CHECK-LABEL: @_CLASS_METHODS_Counter = internal constant
// CHECK-SAME:    { ptr @"\01L_selector_data(classAddTwice:y:)", ptr @".str.{{[0-9]+}}.v{{[0-9]+}}@0:{{[0-9]+}}^i{{[0-9]+}}^i{{[0-9]+}}", ptr @"$sSo7CounterC4mainE13classAddTwice_1yys11MutableCellVys5Int32VG_AJtFZTo" }

// CHECK-LABEL: @_INSTANCE_METHODS_Counter = internal constant
// CHECK-SAME:    { ptr @"\01L_selector_data(initWithSeed:)", ptr @".str.{{[0-9]+}}.@{{[0-9]+}}@0:{{[0-9]+}}^i{{[0-9]+}}", ptr @"$sSo7CounterC4mainE4seedABs11MutableCellVys5Int32VGh_tcfcTo" }
// CHECK-SAME:    { ptr @"\01L_selector_data(addTwice:y:)", ptr @".str.{{[0-9]+}}.v{{[0-9]+}}@0:{{[0-9]+}}^i{{[0-9]+}}^i{{[0-9]+}}", ptr @"$sSo7CounterC4mainE8addTwice_1yys11MutableCellVys5Int32VG_AJtFTo" }
// CHECK-SAME:    { ptr @"\01L_selector_data(copyFrom:to:)", ptr @".str.{{[0-9]+}}.v{{[0-9]+}}@0:{{[0-9]+}}r^i{{[0-9]+}}^i{{[0-9]+}}", ptr @"$sSo7CounterC4mainE4copy4from2toys4CellVys5Int32VG_s07MutableF0VyAJGtFTo" }
// CHECK-SAME:    { ptr @"\01L_selector_data(movePoint:by:)", ptr @".str.{{[0-9]+}}.v{{[0-9]+}}@0:{{[0-9]+}}^{Vec2=ii}{{[0-9]+}}i{{[0-9]+}}", ptr @"$sSo7CounterC4mainE9movePoint_2byys11MutableCellVySo4Vec2VG_s5Int32VtFTo" }
// CHECK-SAME:    { ptr @"\01L_selector_data(addTwiceChecked:y:error:)", ptr @".str.{{[0-9]+}}.{{[Bc]}}{{[0-9]+}}@0:{{[0-9]+}}^i{{[0-9]+}}^i{{[0-9]+}}^@{{[0-9]+}}", ptr @"$sSo7CounterC4mainE15addTwiceChecked_1yys11MutableCellVys5Int32VG_AJtKFTo" }

@objc @implementation extension Counter {
  var value: CInt = 0

  override init() {
    super.init()
  }

  init(seed: borrowing MutableCell<CInt>) {
    seed.value = seed.value &+ 1
    value = seed.value
    super.init()
  }

  // The Objective-C entry point passes the caller's pointers on.
  // CHECK-LABEL: define internal void @"$sSo7CounterC4mainE8addTwice_1yys11MutableCellVys5Int32VG_AJtFTo"(ptr %0, ptr %1, ptr %2, ptr %3)
  // CHECK:         call swiftcc void @"$sSo7CounterC4mainE8addTwice_1yys11MutableCellVys5Int32VG_AJtF"(ptr {{.*}}%2, ptr {{.*}}%3, ptr swiftself %0)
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

// void topAddTwice(int *__single x, int *__single y);
// CHECK-LABEL: define hidden void @topAddTwice(ptr %0, ptr %1)
// CHECK:         call swiftcc void @"$s4main11topAddTwiceyys11MutableCellVys5Int32VG_AGtF"(ptr {{.*}}%0, ptr {{.*}}%1)
@objc @implementation
func topAddTwice(_ x: borrowing MutableCell<CInt>,
                 _ y: borrowing MutableCell<CInt>) {
  x.value = x.value &+ y.value
}
