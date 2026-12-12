// A C++ program calls the static methods of the classes of methods.h, which
// are implemented by safe `@cxx @implementation` functions.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -fexperimental-bounds-safety-attributes \
// RUN:   -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/methods-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name SafeFFImplMethodsExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/methods-execution-main.o \
// RUN:   %S/Inputs/methods-execution.swift \
// RUN:   -o %t/methods-execution
// RUN: %target-codesign %t/methods-execution
// RUN: %target-run %t/methods-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

#include <stdio.h>

#include "methods.h"

int main() {
  int ints[4] = {1, 2, 3, 4};
  long long longs[3] = {10, 20, 30};

  printf("Stats::sum=%d\n", Stats::sum(ints, 4));
  // CHECK: Stats::sum=10
  printf("Stats::sum(empty)=%d\n", Stats::sum(ints, 0));
  // CHECK: Stats::sum(empty)=0

  int filled[3] = {1, 2, 3};
  Stats::fill(filled, 2, 7);
  printf("Stats::fill=%d,%d,%d\n", filled[0], filled[1], filled[2]);
  // CHECK: Stats::fill=7,7,3

  printf("Stats::weighted=%d\n", Stats::weighted(ints, 4, 3));
  // CHECK: Stats::weighted=30

  printf("Stats::total(const int *)=%d\n", Stats::total(ints, 4));
  // CHECK: Stats::total(const int *)=1010
  printf("Stats::total(const long long *)=%lld\n", Stats::total(longs, 3));
  // CHECK: Stats::total(const long long *)=2060
  printf("Stats::total(int)=%d\n", Stats::total(7));
  // CHECK: Stats::total(int)=-7

  // An object of the class, by value.
  Stats stats = {5};
  printf("Stats::biased=%d\n", Stats::biased(ints, 4, stats));
  // CHECK: Stats::biased=15

  // The static overload next to an instance overload.
  printf("Stats::mixed=%d\n", Stats::mixed(ints, 4));
  // CHECK: Stats::mixed=4

  // A nested class, a class in a namespace, and a foreign reference type.
  printf("Stats::Nested::sum=%d\n", Stats::Nested::sum(ints, 4));
  // CHECK: Stats::Nested::sum=110
  printf("Geometry::Shape::area=%d\n", Geometry::Shape::area(ints, 4));
  // CHECK: Geometry::Shape::area=24
  printf("Node::sum=%d\n", Node::sum(ints, 4));
  // CHECK: Node::sum=210

  // Swift callers.
  printf("Stats::sumFromSwift=%d\n", Stats::sumFromSwift(4));
  // CHECK: Stats::sumFromSwift=13110

  return 0;
}
