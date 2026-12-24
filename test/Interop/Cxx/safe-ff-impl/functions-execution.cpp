// A C++ program calls functions of functions.h that are implemented by safe
// `@cxx @implementation` functions.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -fexperimental-bounds-safety-attributes \
// RUN:   -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/functions-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name SafeFFImplExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -emit-module -emit-module-path %t/SafeFFImplExecutionMain.swiftmodule \
// RUN:   -c %S/Inputs/functions-execution.swift \
// RUN:   -o %t/functions-execution-impl.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name SafeFFImplExecutionClient \
// RUN:   -parse-as-library \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs -I %t \
// RUN:   -Xlinker %t/functions-execution-main.o \
// RUN:   -Xlinker %t/functions-execution-impl.o \
// RUN:   %S/Inputs/functions-execution-client.swift \
// RUN:   -o %t/functions-execution
// RUN: %target-codesign %t/functions-execution
// RUN: %target-run %t/functions-execution | %FileCheck %s

// A bad count traps in the entry point. Optimized builds drop the message.

// RUN: env SWIFT_BACKTRACE=enable=no %{python} %S/../../../Inputs/not.py \
// RUN:   "%target-run %t/functions-execution negative-count" \
// RUN:   %if !(swift_test_mode_optimize || swift_test_mode_optimize_size || swift_test_mode_optimize_unchecked || swift_test_mode_optimize_with_implicit_dynamic) %{ 2>&1 | %FileCheck %s --check-prefix=NEGATIVE-COUNT %}
// RUN: env SWIFT_BACKTRACE=enable=no %{python} %S/../../../Inputs/not.py \
// RUN:   "%target-run %t/functions-execution buffer-negative-count" \
// RUN:   %if !(swift_test_mode_optimize || swift_test_mode_optimize_size || swift_test_mode_optimize_unchecked || swift_test_mode_optimize_with_implicit_dynamic) %{ 2>&1 | %FileCheck %s --check-prefix=NEGATIVE-COUNT %}
// RUN: env SWIFT_BACKTRACE=enable=no %{python} %S/../../../Inputs/not.py \
// RUN:   "%target-run %t/functions-execution null-with-count" \
// RUN:   %if !(swift_test_mode_optimize || swift_test_mode_optimize_size || swift_test_mode_optimize_unchecked || swift_test_mode_optimize_with_implicit_dynamic) %{ 2>&1 | %FileCheck %s --check-prefix=NULL-WITH-COUNT %}
// RUN: env SWIFT_BACKTRACE=enable=no %{python} %S/../../../Inputs/not.py \
// RUN:   "%target-run %t/functions-execution or-null-negative-count" \
// RUN:   %if !(swift_test_mode_optimize || swift_test_mode_optimize_size || swift_test_mode_optimize_unchecked || swift_test_mode_optimize_with_implicit_dynamic) %{ 2>&1 | %FileCheck %s --check-prefix=OR-NULL-NEGATIVE-COUNT %}

// NEGATIVE-COUNT: Precondition failed: buffer with negative count
// NULL-WITH-COUNT: Precondition failed: null buffer with non-zero count
// OR-NULL-NEGATIVE-COUNT: Precondition failed: non-null buffer with negative count

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

#include <stdio.h>
#include <string.h>

#include "functions.h"

static int trackedCopies = 0;
static int trackedDestroys = 0;
Tracked::Tracked(int value) : value(value) {}
Tracked::Tracked(const Tracked &other) : value(other.value) { ++trackedCopies; }
Tracked::~Tracked() { ++trackedDestroys; }

void retainSafeNode(SafeNode *node) { ++node->refs; }
void releaseSafeNode(SafeNode *node) { --node->refs; }

static int trap(const char *which) {
  int values[4] = {1, 2, 3, 4};
  int result = 0;
  if (!strcmp(which, "negative-count"))
    result = sumSpan(values, -1);
  else if (!strcmp(which, "buffer-negative-count"))
    result = sumBuffer(values, -1);
  else if (!strcmp(which, "null-with-count"))
    result = sumNullable(nullptr, 4);
  else if (!strcmp(which, "or-null-negative-count"))
    result = sumOrNull(values, -1);
  // Not reached. The test expects a failure exit status.
  printf("not trapped: %d\n", result);
  return 0;
}

int main(int argc, char **argv) {
  if (argc > 1)
    return trap(argv[1]);

  int values[4] = {1, 2, 3, 4};
  int more[4] = {10, 20, 30, 40};

  printf("sumSpan=%d,%d\n", sumSpan(values, 4), sumSpan(values, 0));
  // CHECK: sumSpan=10,0

  fillSpan(more, 2, 7);
  printf("fillSpan=%d,%d,%d,%d\n", more[0], more[1], more[2], more[3]);
  // CHECK: fillSpan=7,7,30,40

  // A `restrict` pointer is a plain span.
  {
    int filled[4] = {1, 2, 3, 4};
    fillRestrict(filled, 3, 9);
    printf("fillRestrict=%d,%d,%d,%d\n", filled[0], filled[1], filled[2],
           filled[3]);
    // CHECK: fillRestrict=9,9,9,4
    printf("sumRestrict=%d\n", sumRestrict(filled, 4));
    // CHECK: sumRestrict=31
    const unsigned char bytes[3] = {1, 2, 250};
    printf("sumRestrictBytes=%d\n", sumRestrictBytes(bytes, 3));
    // CHECK: sumRestrictBytes=253
  }

  // A pointer that may escape is a buffer pointer.
  {
    const int wanted[2] = {9, 3};
    const int *found = findAny(values, 4, wanted, 2);
    const int *missing = findAny(values, 4, wanted, 1);
    printf("findAny=%d,%d\n", (int)(found - values), missing == nullptr);
    // CHECK: findAny=2,1

    elementAfter(more, 4, values, 3) = 42;
    printf("elementAfter=%d,%d,%d,%d\n", more[0], more[1], more[2], more[3]);
    // CHECK: elementAfter=7,7,30,42

    printf("sumEscapingShared=%d\n", sumEscapingShared(values, values + 1, 3));
    // CHECK: sumEscapingShared=15

    printf("sumBuffer=%d,%d\n", sumBuffer(values, 4), sumBuffer(values, 0));
    // CHECK: sumBuffer=10,0
  }

  // A null pointer is an empty span, or `nil` if it is `_or_null`.
  printf("sumNullable=%d,%d\n", sumNullable(values, 4), sumNullable(nullptr, 0));
  // CHECK: sumNullable=10,-1
  printf("sumOrNull=%d,%d,%d\n", sumOrNull(values, 4), sumOrNull(values, 0),
         sumOrNull(nullptr, 4));
  // CHECK: sumOrNull=10,0,-1

  printf("sumShared=%d\n", sumShared(values, values + 1, 3));
  // CHECK: sumShared=15

  // The span has `n * scale` elements, and `n` and `scale` are passed on.
  printf("sumScaled=%d\n", sumScaled(values, 2, 2));
  // CHECK: sumScaled=4202

  printf("sumFour=%d\n", sumFour(values));
  // CHECK: sumFour=10
  // A count behind a cast is passed on.
  printf("sumCast=%d\n", sumCast(values, 3));
  // CHECK: sumCast=603
  printf("sumCountFirst=%d\n", sumCountFirst(2, values));
  // CHECK: sumCountFirst=3
  printf("sumLongCount=%d\n", sumLongCount(values, 4));
  // CHECK: sumLongCount=10

  printf("sumRenamed=%d\n", sumRenamed(values, 4));
  // CHECK: sumRenamed=10
  printf("sumLabeled=%d\n", sumLabeled(values, 4, 3));
  // CHECK: sumLabeled=30

  Pair pair = {2, 5};
  printf("sumWithPair=%d\n", sumWithPair(values, 4, pair));
  // CHECK: sumWithPair=20

  // The C++ caller copies the argument and the copy is destroyed once.
  {
    Tracked tracked(100);
    int sum = sumWithTracked(tracked, values, 4);
    printf("sumWithTracked=%d copies=%d destroys=%d\n", sum, trackedCopies,
           trackedDestroys);
    // CHECK: sumWithTracked=110 copies=1 destroys=1
  }

  {
    SafeNode node;
    node.value = 1000;
    printf("sumWithNode=%d refs=%d\n", sumWithNode(&node, values, 4),
           node.refs);
    // CHECK: sumWithNode=1010 refs=1
  }

  // With the same memory as both spans the sum sees what was written.
  {
    int aliased[4] = {5, 6, 7, 8};
    int separate[4] = {5, 6, 7, 8};
    printf("fillThenSum=%d,%d\n", fillThenSum(aliased, 4, aliased, 4),
           fillThenSum(separate, 4, values, 4));
    // CHECK: fillThenSum=-22,0
  }

  printf("sumExternC=%d\n", sumExternC(values, 4));
  // CHECK: sumExternC=10
  printf("sumInternal=%d\n", sumInternal(values, 4));
  // CHECK: sumInternal=10

  // Swift callers, in the implementing module and in another one.
  printf("sumFromSwift=%d\n", sumFromSwift(4));
  // CHECK: sumFromSwift=10
  printf("sumFromClient=%d\n", sumFromClient(4));
  // CHECK: sumFromClient=110

  return 0;
}
