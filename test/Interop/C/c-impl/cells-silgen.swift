// A cell parameter of a `@c @implementation` is passed `@in_guaranteed`, as
// the pointer of the C declaration.

// RUN: %target-swift-emit-silgen \
// RUN:   -module-name main \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s

import CCells

// int observe(int *__single _Nonnull a, int *__single _Nonnull b);
// CHECK-LABEL: sil {{.*}}[asmname "observe"] [ossa] @$s4main7observeys5Int32Vs11MutableCellVyADG_AGtFTo : $@convention(c) (@in_guaranteed MutableCell<Int32>, @in_guaranteed MutableCell<Int32>) -> Int32 {
// CHECK:       bb0(%0 : $*MutableCell<Int32>, %1 : $*MutableCell<Int32>):
// CHECK:         mark_unresolved_non_copyable_value [no_consume_or_assign] %0
// CHECK:         mark_unresolved_non_copyable_value [no_consume_or_assign] %1
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main7observeys5Int32Vs11MutableCellVyADG_AGtFTo'
@c @implementation
public func observe(_ a: borrowing MutableCell<CInt>,
                    _ b: borrowing MutableCell<CInt>) -> CInt {
  a.value = 1
  b.value = 2
  return a.value
}

// int readTwice(const int *__single _Nonnull a, int *__single _Nonnull b);
// CHECK-LABEL: sil {{.*}}[asmname "readTwice"] [ossa] @$s4main9readTwiceys5Int32Vs4CellVyADG_s07MutableE0VyADGtFTo : $@convention(c) (@in_guaranteed Cell<Int32>, @in_guaranteed MutableCell<Int32>) -> Int32 {
@c @implementation
public func readTwice(_ a: borrowing Cell<CInt>,
                      _ b: borrowing MutableCell<CInt>) -> CInt {
  let x = a.value
  b.value = x &+ 99
  return a.value &+ x
}

// void moveBy(struct Point *__single _Nonnull p, int dx, int dy);
// CHECK-LABEL: sil {{.*}}[asmname "moveBy"] [ossa] @$s4main6moveByyys11MutableCellVySo5PointVG_s5Int32VAItFTo : $@convention(c) (@in_guaranteed MutableCell<Point>, Int32, Int32) -> () {
@c @implementation
public func moveBy(_ p: borrowing MutableCell<Point>, _ dx: CInt, _ dy: CInt) {
  p.value = Point(x: p.value.x &+ dx, y: p.value.y &+ dy)
}

// An implementation without a cell is bridged like the C declaration too.

// void fill(int *_Nonnull p, int n, int value);
// CHECK-LABEL: sil {{.*}}[asmname "fill"] [ossa] @$s4main4fillyySpys5Int32VG_A2DtFTo : $@convention(c) (UnsafeMutablePointer<Int32>, Int32, Int32) -> () {
@c @implementation
public func fill(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ value: CInt) {
  for i in 0..<Int(n) {
    p[i] = value
  }
}
