// A C++ program calls the overloads of overloads.h that are implemented by
// safe `@cxx @implementation` functions.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -fexperimental-bounds-safety-attributes \
// RUN:   -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/overloads-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name SafeFFImplOverloadsExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/overloads-execution-main.o \
// RUN:   %S/Inputs/overloads-execution.swift \
// RUN:   -o %t/overloads-execution
// RUN: %target-codesign %t/overloads-execution
// RUN: %target-run %t/overloads-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

#include <stdio.h>

#include "overloads.h"

int main() {
  int ints[4] = {1, 2, 3, 4};
  const int constInts[4] = {1, 2, 3, 4};
  long long longs[3] = {10, 20, 30};
  double doubles[2] = {0.5, 1.5};

  printf("total(const int *)=%d\n", total(ints, 4));
  // CHECK: total(const int *)=10
  printf("total(const long long *)=%lld\n", total(longs, 3));
  // CHECK: total(const long long *)=1000000000060
  printf("total(const int *, scale)=%d\n", total(ints, 4, 5));
  // CHECK: total(const int *, scale)=50
  printf("total(int)=%d\n", total(7));
  // CHECK: total(int)=-7

  printf("touch(const int *)=%d\n", touch(constInts, 4));
  // CHECK: touch(const int *)=4
  int touched[2] = {1, 2};
  int touchResult = touch(touched, 2);
  printf("touch(int *)=%d,%d,%d\n", touchResult, touched[0], touched[1]);
  // CHECK: touch(int *)=-2,101,102

  printf("scaled(int)=%d\n", scaled(ints, 4, 3));
  // CHECK: scaled(int)=30
  printf("scaled(double)=%.1f\n", scaled(ints, 4, 0.5));
  // CHECK: scaled(double)=5.0

  printf("count(const int *)=%d\n", count(ints, 4));
  // CHECK: count(const int *)=4
  printf("count(const long long *)=%d\n", count(longs, 3));
  // CHECK: count(const long long *)=30

  // One implemented by a safe function, one the ordinary way.
  printf("partial=%d,%d\n", partial(ints, 4), partial(longs, 3));
  // CHECK: partial=4,30

  // A function template among the overloads.
  printf("generic=%d,%d,%.1f\n", generic(ints, 4), generic(longs, 3),
         generic(doubles[1]));
  // CHECK: generic=4,30,1.5

  // Overloads by a C++ reference.
  Widget widget = {5};
  const Widget &constWidget = widget;
  int changed = byReference(ints, 4, widget);
  printf("byReference(Widget &)=%d,%d\n", changed, widget.value);
  // CHECK: byReference(Widget &)=9,9
  printf("byReference(const Widget &)=%d\n", byReference(ints, 4, constWidget));
  // CHECK: byReference(const Widget &)=-13

  // Swift callers.
  printf("totalFromSwift=%d\n", totalFromSwift(4));
  // CHECK: totalFromSwift=3154

  return 0;
}
