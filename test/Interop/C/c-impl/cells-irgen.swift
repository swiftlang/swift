// A cell parameter of a `@c @implementation`, a `Ref`, is the `__single`
// pointer, and the body accesses the object through it.

// RUN: %target-swift-emit-ir \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s

// A debug stdlib doesn't inline writes to a cell.
// REQUIRES: optimized_stdlib

import CCells

// int observe(int *__single _Nonnull a, int *__single _Nonnull b);
// CHECK-LABEL: define{{.*}} i32 @observe(ptr %0, ptr %1)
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
@c @implementation
public func observe(_ a: Ref<MutableCell<CInt>>,
                    _ b: Ref<MutableCell<CInt>>) -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

// int readTwice(const int *__single _Nonnull a, int *__single _Nonnull b);
// CHECK-LABEL: define{{.*}} i32 @readTwice(ptr %0, ptr %1)
@c @implementation
public func readTwice(_ a: Ref<Cell<CInt>>,
                      _ b: Ref<MutableCell<CInt>>) -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

// void moveBy(struct Point *__single _Nonnull p, int dx, int dy);
// CHECK-LABEL: define{{.*}} void @moveBy(ptr %0, i32 %1, i32 %2)
@c @implementation
public func moveBy(_ p: Ref<MutableCell<Point>>, _ dx: CInt, _ dy: CInt) {
  p.value.value = Point(x: p.value.value.x &+ dx, y: p.value.value.y &+ dy)
}

// int readNullable(const int *__single _Nullable p);
// CHECK-LABEL: define{{.*}} i32 @readNullable(ptr %0)
// CHECK:         icmp eq ptr %0, null
@c @implementation
public func readNullable(_ p: Ref<Cell<CInt>>?) -> CInt {
  guard let p else { return -1 }
  return p.value.value
}
