// A cell parameter of a `@c @implementation` is the `__single` pointer, and
// the body accesses the object through it.

// RUN: %target-swift-emit-ir \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s

import CCells

// int observe(int *__single _Nonnull a, int *__single _Nonnull b);
// CHECK-LABEL: define{{.*}} i32 @observe(ptr %0, ptr %1)
// CHECK:         [[A:%.*]] = getelementptr inbounds{{.*}} %Ts5Int32V, ptr %0
// CHECK-NEXT:    store i32 1, ptr [[A]]
// CHECK:         [[B:%.*]] = getelementptr inbounds{{.*}} %Ts5Int32V, ptr %1
// CHECK-NEXT:    store i32 2, ptr [[B]]
// CHECK:         [[A_AGAIN:%.*]] = getelementptr inbounds{{.*}} %Ts5Int32V, ptr %0
// CHECK-NEXT:    load i32, ptr [[A_AGAIN]]
@c @implementation
public func observe(_ a: borrowing MutableCell<CInt>,
                    _ b: borrowing MutableCell<CInt>) -> CInt {
  a.value = 1
  b.value = 2
  return a.value
}

// int readTwice(const int *__single _Nonnull a, int *__single _Nonnull b);
// CHECK-LABEL: define{{.*}} i32 @readTwice(ptr %0, ptr %1)
@c @implementation
public func readTwice(_ a: borrowing Cell<CInt>,
                      _ b: borrowing MutableCell<CInt>) -> CInt {
  let x = a.value
  b.value = x &+ 99
  return a.value &+ x
}

// void moveBy(struct Point *__single _Nonnull p, int dx, int dy);
// CHECK-LABEL: define{{.*}} void @moveBy(ptr %0, i32 %1, i32 %2)
@c @implementation
public func moveBy(_ p: borrowing MutableCell<Point>, _ dx: CInt, _ dy: CInt) {
  p.value = Point(x: p.value.x &+ dx, y: p.value.y &+ dy)
}
