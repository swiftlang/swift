// C++ calls methods implemented with a `Ref` of a cell as `self`, passing
// arguments that alias the object, and gets the C++ result from each.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/cell-self-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name CellSelfExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/cell-self-execution-main.o \
// RUN:   %S/Inputs/cell-self-execution.swift \
// RUN:   -o %t/cell-self-execution
// RUN: %target-codesign %t/cell-self-execution
// RUN: %target-run %t/cell-self-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: stdlib_6_2_runtime
// REQUIRES: swift_feature_CxxImplementation

#include <stdio.h>

#include "cell-self.h"

static Counter global{1};
static void writeGlobal() { global.count = 7; }

static int copies = 0;

Tracked::Tracked(int value) : value(value) {}
Tracked::Tracked(const Tracked &other) : value(other.value) { ++copies; }
Tracked::~Tracked() {}

// Dispatch virtually through a pointer whose dynamic type the compiler cannot
// see through.
__attribute__((noinline)) static int callArea(const Shape *shape) {
  return shape->area();
}
__attribute__((noinline)) static void callGrow(Shape *shape, int by) {
  shape->grow(by);
}

int main() {
  // An argument that aliases the object.

  Counter a{1};
  a.absorbTwice(a.count);
  printf("a.absorbTwice(a.count): %d\n", a.count);
  // CHECK: a.absorbTwice(a.count): 4

  Counter b{1};
  b.addTwice(b.count);
  printf("b.addTwice(b.count): %d\n", b.count);
  // CHECK-NEXT: b.addTwice(b.count): 4

  Counter c{1};
  c.absorb(c);
  printf("c.absorb(c): %d\n", c.count);
  // CHECK-NEXT: c.absorb(c): 4

  // A callback that writes the object.

  int around = global.readAroundCallback(writeGlobal);
  printf("global.readAroundCallback(writeGlobal): %d\n", around);
  // CHECK-NEXT: global.readAroundCallback(writeGlobal): 107

  // The const/non-const pair, overloads, a renamed implementation.

  Counter d{0};
  const Counter &constD = d;
  int nonConstWhich = d.which();
  int constWhich = constD.which();
  printf("which: %d %d\n", nonConstWhich, constWhich);
  // CHECK-NEXT: which: 1 0

  d.bump(2);
  d.bump(3.0);
  printf("d.bump: %d\n", d.count);
  // CHECK-NEXT: d.bump: 32

  d.renamedTarget();
  printf("d.renamedTarget: %d\n", d.count);
  // CHECK-NEXT: d.renamedTarget: 42

  // Swift calls the method through its imported declaration.

  int bumped = callBump(d, 8);
  printf("callBump(d, 8): %d %d\n", bumped, d.count);
  // CHECK-NEXT: callBump(d, 8): 50 42

  // Member operators.

  Vector v{1};
  Vector &result = (v += v);
  printf("v += v: %d %d\n", v.x, &result == &v);
  // CHECK-NEXT: v += v: 4 1
  Vector w{4};
  bool equal = v == w;
  printf("v == w: %d\n", equal);
  // CHECK-NEXT: v == w: 1

  // An indirect result.

  Holder holder{3};
  Triple triple = holder.spread(4);
  printf("holder.spread(4): %lld %lld %lld\n", triple.a, triple.b, triple.c);
  // CHECK-NEXT: holder.spread(4): 3 7 12

  // Virtual methods.

  Shape shape;
  shape.sides = 4;
  callGrow(&shape, 1);
  int area = callArea(&shape);
  printf("shape: %d\n", area);
  // CHECK-NEXT: shape: 50

  // A class with a copy constructor is not copied.

  Tracked tracked(1);
  tracked.touch();
  printf("tracked.touch(): %d, %d copies\n", tracked.value, copies);
  // CHECK-NEXT: tracked.touch(): 2, 0 copies

  // A struct of a namespace.

  geometry::Point point{1};
  point.moveBy(2);
  printf("point.moveBy(2): %d\n", point.x);
  // CHECK-NEXT: point.moveBy(2): 3

  return 0;
}
