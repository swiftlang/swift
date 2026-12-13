// A C++ program calls, through base class pointers and references, the
// virtual methods of virtual.h that are implemented by safe
// `@cxx @implementation` functions, next to overrides defined in C++. A
// Swift caller is dispatched the same way.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -fexperimental-bounds-safety-attributes \
// RUN:   -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/virtual-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name SafeFFImplVirtualExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/virtual-execution-main.o \
// RUN:   %S/Inputs/virtual-execution.swift \
// RUN:   -o %t/virtual-execution
// RUN: %target-codesign %t/virtual-execution
// RUN: %target-run %t/virtual-execution \
// RUN:   | %FileCheck %s --check-prefixes=CHECK,CHECK-%target-abi

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

#include <stdio.h>
#include <typeinfo>

#include "virtual.h"

// The C++ bodies. Swift defines the rest.
int Shape::native(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const {
  return 50;
}
int Circle::area(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const {
  return 3000 + n;
}
void Circle::fill(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) {
  for (int i = 0; i < n; ++i)
    p[i] = 9;
}
int Second::fromSecond(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                       int n) const {
  return -1;
}
int Abstract::anchor() const { return -1; }
int Animal::unmarked(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                     int n) const {
  return -1;
}

// Retains minus releases.
static int liveShapes = 0;

void retainShape(Shape *) { ++liveShapes; }
void releaseShape(Shape *) { --liveShapes; }
void retainAbstract(Abstract *) {}
void releaseAbstract(Abstract *) {}

// Virtual calls the compiler cannot devirtualize.
__attribute__((noinline)) static int area(const Shape *shape, const int *p,
                                          int n) {
  return shape->area(p, n);
}
__attribute__((noinline)) static void fill(Shape *shape, int *p, int n) {
  shape->fill(p, n);
}
__attribute__((noinline)) static int native(const Shape *shape, const int *p,
                                            int n) {
  return shape->native(p, n);
}
__attribute__((noinline)) static int fromSecond(const Second *second,
                                                const int *p, int n) {
  return second->fromSecond(p, n);
}
__attribute__((noinline)) static int pure(const Abstract *abstract,
                                          const int *p, int n) {
  return abstract->pure(p, n);
}
__attribute__((noinline)) static int sound(const Animal &animal, const int *p,
                                           int n) {
  return animal.sound(p, n);
}
__attribute__((noinline)) static void paint(Painter *painter, int *p, int n) {
  painter->paint(p, n);
}

int main() {
  int ints[4] = {1, 2, 3, 4};
  long long longs[3] = {10, 20, 30};

  Shape shape;
  shape.sides = 5;
  Circle circle;
  circle.sides = 0;
  Square square;
  square.sides = 4;

  // The class of the object decides between the method of the base class
  // and an override, both in Swift, and an override in C++.
  printf("area=%d,%d,%d\n", area(&shape, ints, 4), area(&circle, ints, 4),
         area(&square, ints, 4));
  // CHECK: area=15,3004,410

  // A call that is not dispatched reaches the method of the base class.
  printf("Shape::area=%d\n", square.Shape::area(ints, 4));
  // CHECK: Shape::area=14

  int filled[3][2] = {{0, 0}, {0, 0}, {0, 0}};
  fill(&shape, filled[0], 1);
  fill(&circle, filled[1], 2);
  fill(&square, filled[2], 2);
  printf("fill=%d%d,%d%d,%d%d\n", filled[0][0], filled[0][1], filled[1][0],
         filled[1][1], filled[2][0], filled[2][1]);
  // CHECK: fill=50,99,44

  // An override in Swift of a method defined in C++.
  printf("native=%d,%d,%d\n", native(&shape, ints, 4),
         native(&circle, ints, 4), native(&square, ints, 4));
  // CHECK: native=50,50,450

  const Shape *base = &square;
  printf("total=%d,%lld\n", base->total(ints, 4), base->total(longs, 3));
  // CHECK: total=1010,2060
  printf("plain=%d corners=%d\n", base->plain(ints, 4),
         square.corners(ints, 3));
  // CHECK: plain=-10 corners=12

  // The type information comes with the key function.
  printf("typeid=%d,%d\n", typeid(*base) == typeid(Square),
         typeid(*base) == typeid(Shape));
  // CHECK: typeid=1,0

  // An override reached through a base class that is not the primary one.
  // FIXME: The Microsoft ABI passes `this` pointing to the Second subobject,
  // but the Swift implementation does not adjust it back to the Multi.
#ifndef _MSC_VER
  Multi multi;
  multi.sides = 2;
  multi.second = 7;
  printf("Multi::fromSecond=%d\n", fromSecond(&multi, ints, 4));
  // CHECK-SYSV: Multi::fromSecond=19
#endif

  // The override of a pure virtual method.
  Concrete concrete;
  printf("Concrete::pure=%d\n", pure(&concrete, ints, 4));
  // CHECK: Concrete::pure=18

  // A Swift caller with the object as a `Shape`.
  printf("callArea=%d,%d,%d live=%d\n", callArea(&shape, ints, 4),
         callArea(&circle, ints, 4), callArea(&square, ints, 4), liveShapes);
  // CHECK: callArea=15,3004,410 live=0

  // Value types.
  Animal animal;
  animal.legs = 4;
  Dog dog;
  dog.legs = 4;
  printf("sound=%d,%d\n", sound(animal, ints, 4), sound(dog, ints, 4));
  // CHECK: sound=14,114

  int fed[3] = {0, 0, 0};
  Animal *animalPointer = &animal;
  animalPointer->feed(fed, 2);
  printf("feed=%d,%d,%d legs=%d\n", fed[0], fed[1], fed[2], animal.legs);
  // CHECK: feed=4,4,0 legs=5

  // A `restrict` pointer.
  Painter painter;
  painter.color = 6;
  int painted[3] = {1, 2, 3};
  paint(&painter, painted, 2);
  printf("paint=%d,%d,%d\n", painted[0], painted[1], painted[2]);
  // CHECK: paint=6,6,3

  return 0;
}
