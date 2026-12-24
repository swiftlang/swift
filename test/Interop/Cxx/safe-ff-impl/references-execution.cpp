// A C++ program calls the functions of references.h, which take C++
// references and are implemented by safe `@cxx @implementation` functions.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -fexperimental-bounds-safety-attributes \
// RUN:   -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/references-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name SafeFFImplReferencesExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/references-execution-main.o \
// RUN:   %S/Inputs/references-execution.swift \
// RUN:   -o %t/references-execution
// RUN: %target-codesign %t/references-execution
// RUN: %target-run %t/references-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

#include <stdio.h>

#include "references.h"

int Tracked::copies = 0;
Tracked::Tracked(int value) : value(value) {}
Tracked::Tracked(const Tracked &other) : value(other.value) { ++copies; }
Tracked::~Tracked() {}

int main() {
  int ints[4] = {1, 2, 3, 4};

  // A const reference, to an object and to a temporary.
  int filled[3] = {1, 2, 3};
  int seven = 7;
  fillFrom(filled, 2, seven);
  printf("fillFrom=%d,%d,%d\n", filled[0], filled[1], filled[2]);
  // CHECK: fillFrom=7,7,3
  fillFrom(filled, 3, 9);
  printf("fillFrom(temporary)=%d,%d,%d\n", filled[0], filled[1], filled[2]);
  // CHECK: fillFrom(temporary)=9,9,9

  // Through a reference that is not const the implementation changes the
  // object.
  int counter = 100;
  countInto(ints, 4, counter);
  printf("countInto=%d\n", counter);
  // CHECK: countInto=104

  // A class behind the reference.
  Pair pair = {1000, 2};
  printf("sumWith=%d\n", sumWith(ints, 4, pair));
  // CHECK: sumWith=1020
  Pair range = {100, -100};
  minMax(ints, 4, range);
  printf("minMax=%d,%d\n", range.first, range.second);
  // CHECK: minMax=1,4

  // An object of a class that is not trivially copyable is not copied.
  Tracked tracked(9);
  printf("sumTracked=%d\n", sumTracked(ints, 4, tracked));
  // CHECK: sumTracked=13
  storeTracked(ints, 3, tracked);
  printf("storeTracked=%d copies=%d\n", tracked.value, Tracked::copies);
  // CHECK: storeTracked=3 copies=0

  // The object of a foreign reference type.
  Node node = {20};
  printf("sumNode=%d\n", sumNode(ints, 4, node));
  // CHECK: sumNode=24
  storeNode(ints, 2, node);
  printf("storeNode=%d\n", node.value);
  // CHECK: storeNode=2

  // A pointer behind the reference.
  const int *cursor = ints;
  printf("firstAfter=%d\n", firstAfter(ints, 2, cursor));
  // CHECK: firstAfter=3
  advance(ints, 3, cursor);
  printf("advance=%d\n", *cursor);
  // CHECK: advance=4

  // Two references.
  int result = 1;
  scaleInto(ints, 4, 3, result);
  printf("scaleInto=%d\n", result);
  // CHECK: scaleInto=31

  // Members.
  int sum = 0;
  Maths::sumInto(ints, 4, sum);
  printf("Maths::sumInto=%d\n", sum);
  // CHECK: Maths::sumInto=10

  Accumulator accumulator = {50};
  const Accumulator &constAccumulator = accumulator;
  printf("Accumulator::scaled=%d\n", constAccumulator.scaled(ints, 4, 2));
  // CHECK: Accumulator::scaled=70
  Accumulator other = {5};
  accumulator.drain(ints, 4, other);
  printf("Accumulator::drain=%d,%d\n", accumulator.total, other.total);
  // CHECK: Accumulator::drain=59,0
  Accumulator::reset(ints, 3, accumulator);
  printf("Accumulator::reset=%d\n", accumulator.total);
  // CHECK: Accumulator::reset=3

  // Swift callers.
  printf("referencesFromSwift=%d\n", referencesFromSwift(4));
  // CHECK: referencesFromSwift=44105110

  return 0;
}
