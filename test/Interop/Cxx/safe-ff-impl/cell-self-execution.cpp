// A C++ program calls the methods of the classes of cell-self.h, which are
// implemented by safe `@cxx @implementation` functions in extensions of a
// `Ref` of a cell.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -fexperimental-bounds-safety-attributes \
// RUN:   -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/cell-self-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name SafeFFImplCellSelfExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/cell-self-execution-main.o \
// RUN:   %S/Inputs/cell-self-execution.swift \
// RUN:   -o %t/cell-self-execution
// RUN: %target-codesign %t/cell-self-execution
// RUN: %target-run %t/cell-self-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: stdlib_6_2_runtime
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

#include <stdio.h>

#include "cell-self.h"

int Tracked::copies = 0;
Tracked::Tracked(int value) : value(value) {}
Tracked::Tracked(const Tracked &other) : value(other.value) { ++copies; }
Tracked::~Tracked() {}

// A subclass that C++ defines.
struct Square : Shape {
  int area(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const override {
    return sides * sides;
  }
};

// Dispatch virtually through a pointer whose dynamic type the compiler cannot
// see through.
__attribute__((noinline)) static int callArea(const Shape *shape, const int *p,
                                              int n) {
  return shape->area(p, n);
}
__attribute__((noinline)) static void callGrow(Shape *shape, int *p, int n) {
  shape->grow(p, n);
}

int main() {
  int ints[4] = {1, 2, 3, 4};
  long long longs[3] = {10, 20, 30};

  Counter counter = {5};
  const Counter &constCounter = counter;

  printf("Counter::sum=%d\n", constCounter.sum(ints, 4));
  // CHECK: Counter::sum=15
  int filled[3] = {1, 2, 3};
  counter.fill(filled, 2);
  printf("Counter::fill=%d,%d,%d count=%d\n", filled[0], filled[1], filled[2],
         counter.count);
  // CHECK: Counter::fill=105,105,3 count=6

  // The buffer is the object. The method sees what it wrote.
  printf("Counter::sum over the object=%d\n",
         constCounter.sum(&counter.count, 1));
  // CHECK: Counter::sum over the object=12
  counter.fill(&counter.count, 1);
  printf("Counter::fill over the object count=%d\n", counter.count);
  // CHECK: Counter::fill over the object count=107
  counter.count = 5;

  // A const and a non-const overload.
  printf("Counter::which() const=%d\n", constCounter.which(ints, 4));
  // CHECK: Counter::which() const=105
  printf("Counter::which()=%d\n", counter.which(ints, 4));
  // CHECK: Counter::which()=205

  // Overloads, one of them implemented the ordinary way.
  printf("Counter::measure(const int *)=%d\n", constCounter.measure(ints, 4));
  // CHECK: Counter::measure(const int *)=4
  printf("Counter::measure(const long long *)=%d\n",
         constCounter.measure(longs, 3));
  // CHECK: Counter::measure(const long long *)=-3
  printf("Counter::measure(int)=%d\n", constCounter.measure(7));
  // CHECK: Counter::measure(int)=12

  printf("Counter::weighted=%d\n", constCounter.weighted(ints, 4, 3));
  // CHECK: Counter::weighted=35
  printf("Counter::stored=%d\n", constCounter.stored(ints, 4));
  // CHECK: Counter::stored=20
  int restricted[3] = {1, 2, 3};
  counter.refill(restricted, 2);
  printf("Counter::refill=%d,%d,%d count=%d\n", restricted[0], restricted[1],
         restricted[2], counter.count);
  // CHECK: Counter::refill=5,5,3 count=7
  counter.count = 5;

  int result = 0;
  constCounter.sumInto(result, ints, 4);
  printf("Counter::sumInto=%d\n", result);
  // CHECK: Counter::sumInto=15

  // One overload implemented in an extension of the struct.
  printf("Counter::mixed() const=%d\n", constCounter.mixed(ints, 4));
  // CHECK: Counter::mixed() const=305
  printf("Counter::mixed()=%d\n", counter.mixed(ints, 4));
  // CHECK: Counter::mixed()=406
  counter.count = 5;

  // A class that is not trivially copyable is not copied.
  Tracked tracked(9);
  const Tracked &constTracked = tracked;
  int trackedSum = constTracked.sum(ints, 4);
  printf("Tracked::sum=%d copies=%d\n", trackedSum, Tracked::copies);
  // CHECK: Tracked::sum=19 copies=0

  Geometry::Point point = {1};
  point.moveBy(ints, 4);
  printf("Geometry::Point::moveBy=%d\n", point.x);
  // CHECK: Geometry::Point::moveBy=11

  // Virtual methods are dispatched.
  Shape shape;
  shape.sides = 3;
  Square square;
  square.sides = 4;
  int two[2] = {1, 2};
  printf("Shape::area=%d\n", callArea(&shape, two, 2));
  // CHECK: Shape::area=6
  printf("Square::area=%d\n", callArea(&square, two, 2));
  // CHECK: Square::area=16
  callGrow(&square, two, 2);
  printf("Shape::grow=%d,%d sides=%d\n", two[0], two[1], square.sides);
  // CHECK: Shape::grow=4,4 sides=6
  printf("Shape::plain=%d\n", square.plain(ints, 4));
  // CHECK: Shape::plain=10

  // Swift callers of the safe methods.
  printf("Counter::sumFromSwift=%d\n", constCounter.sumFromSwift(4));
  // CHECK: Counter::sumFromSwift=1765

  return 0;
}
