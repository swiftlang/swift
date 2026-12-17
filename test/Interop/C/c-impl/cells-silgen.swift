// A cell parameter of a `@c @implementation` is a `Ref`, passed directly and
// guaranteed: it is the pointer of the C declaration, borrowed from the caller.

// RUN: %target-swift-emit-silgen \
// RUN:   -module-name main \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s

import CCells

// int observe(int *__single _Nonnull a, int *__single _Nonnull b);
// CHECK-LABEL: sil {{.*}}[asmname "observe"] [ossa] @$s4main7observeys5Int32Vs3RefVys11MutableCellVyADGG_AJtFTo : $@convention(c) (@guaranteed Ref<MutableCell<Int32>>, @guaranteed Ref<MutableCell<Int32>>) -> Int32 {
// CHECK:       bb0(%0 : @guaranteed $Ref<MutableCell<Int32>>, %1 : @guaranteed $Ref<MutableCell<Int32>>):
// CHECK-NOT:     {{copy_addr|load \[copy\]|load \[take\]|destroy_addr}}
// CHECK:       } // end sil function '$s4main7observeys5Int32Vs3RefVys11MutableCellVyADGG_AJtFTo'
@c @implementation
public func observe(_ a: Ref<MutableCell<CInt>>,
                    _ b: Ref<MutableCell<CInt>>) -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

// int readTwice(const int *__single _Nonnull a, int *__single _Nonnull b);
// CHECK-LABEL: sil {{.*}}[asmname "readTwice"] [ossa] @$s4main9readTwiceys5Int32Vs3RefVys4CellVyADGG_AFys07MutableF0VyADGGtFTo : $@convention(c) (@guaranteed Ref<Cell<Int32>>, @guaranteed Ref<MutableCell<Int32>>) -> Int32 {
@c @implementation
public func readTwice(_ a: Ref<Cell<CInt>>,
                      _ b: Ref<MutableCell<CInt>>) -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

// void moveBy(struct Point *__single _Nonnull p, int dx, int dy);
// CHECK-LABEL: sil {{.*}}[asmname "moveBy"] [ossa] @$s4main6moveByyys3RefVys11MutableCellVySo5PointVGG_s5Int32VALtFTo : $@convention(c) (@guaranteed Ref<MutableCell<Point>>, Int32, Int32) -> () {
@c @implementation
public func moveBy(_ p: Ref<MutableCell<Point>>, _ dx: CInt, _ dy: CInt) {
  p.value.value = Point(x: p.value.value.x &+ dx, y: p.value.value.y &+ dy)
}

// An implementation without a cell is bridged like the C declaration too.

// int readNullable(const int *__single _Nullable p);
// CHECK-LABEL: sil {{.*}}[asmname "readNullable"] [ossa] @$s4main12readNullableys5Int32Vs3RefVys4CellVyADGGSgFTo : $@convention(c) (@guaranteed Optional<Ref<Cell<Int32>>>) -> Int32 {
@c @implementation
public func readNullable(_ p: Ref<Cell<CInt>>?) -> CInt {
  guard let p else { return -1 }
  return p.value.value
}

// void fill(int *_Nonnull p, int n, int value);
// CHECK-LABEL: sil {{.*}}[asmname "fill"] [ossa] @$s4main4fillyySpys5Int32VG_A2DtFTo : $@convention(c) (UnsafeMutablePointer<Int32>, Int32, Int32) -> () {
@c @implementation
public func fill(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ value: CInt) {
  for i in 0..<Int(n) {
    p[i] = value
  }
}
