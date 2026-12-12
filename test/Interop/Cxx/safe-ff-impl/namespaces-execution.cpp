// A C++ program calls the members of the namespaces of namespaces.h, which
// are implemented by safe `@cxx @implementation` functions.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -fexperimental-bounds-safety-attributes \
// RUN:   -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/namespaces-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name SafeFFImplNamespacesExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/namespaces-execution-main.o \
// RUN:   %S/Inputs/namespaces-execution.swift \
// RUN:   -o %t/namespaces-execution
// RUN: %target-codesign %t/namespaces-execution
// RUN: %target-run %t/namespaces-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

#include <stdio.h>

#include "namespaces.h"

int main() {
  int ints[4] = {1, 2, 3, 4};
  long long longs[3] = {10, 20, 30};

  printf("Outer::sum=%d\n", Outer::sum(ints, 4));
  // CHECK: Outer::sum=10
  printf("Outer::sum(empty)=%d\n", Outer::sum(ints, 0));
  // CHECK: Outer::sum(empty)=0

  int filled[3] = {1, 2, 3};
  Outer::fill(filled, 2, 7);
  printf("Outer::fill=%d,%d,%d\n", filled[0], filled[1], filled[2]);
  // CHECK: Outer::fill=7,7,3

  printf("Outer::weighted=%d\n", Outer::weighted(ints, 4, 3));
  // CHECK: Outer::weighted=30

  printf("Outer::total(const int *)=%d\n", Outer::total(ints, 4));
  // CHECK: Outer::total(const int *)=1010
  printf("Outer::total(const long long *)=%lld\n", Outer::total(longs, 3));
  // CHECK: Outer::total(const long long *)=2060
  printf("Outer::total(int)=%d\n", Outer::total(7));
  // CHECK: Outer::total(int)=-7

  // An inline namespace and a namespace that is reopened.
  printf("Outer::versioned=%d\n", Outer::versioned(ints, 4));
  // CHECK: Outer::versioned=4
  printf("Outer::reopened=%d\n", Outer::reopened(ints, 4));
  // CHECK: Outer::reopened=-4

  // The same name in a nested namespace and at the top level.
  printf("Outer::Inner::sum=%d\n", Outer::Inner::sum(ints, 4));
  // CHECK: Outer::Inner::sum=110
  printf("sum=%d\n", sum(ints, 4));
  // CHECK: sum=20

  // Swift callers.
  printf("Outer::sumFromSwift=%d\n", Outer::sumFromSwift(4));
  // CHECK: Outer::sumFromSwift=123110

  return 0;
}
