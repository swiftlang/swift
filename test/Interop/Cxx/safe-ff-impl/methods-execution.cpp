// A C++ program calls the methods of the classes of methods.h, which are
// implemented by safe `@cxx @implementation` functions.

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

// A bad count traps in the entry point. Optimized builds drop the message.

// RUN: env SWIFT_BACKTRACE=enable=no %{python} %S/../../../Inputs/not.py \
// RUN:   "%target-run %t/methods-execution buffer-negative-count" \
// RUN:   %if !(swift_test_mode_optimize || swift_test_mode_optimize_size || swift_test_mode_optimize_unchecked || swift_test_mode_optimize_with_implicit_dynamic) %{ 2>&1 | %FileCheck %s --check-prefix=NEGATIVE-COUNT %}

// NEGATIVE-COUNT: Precondition failed: buffer with negative count

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

#include <stdio.h>

#include "methods.h"

int Tracked::copies = 0;
Tracked::Tracked(int value) : value(value) {}
Tracked::Tracked(const Tracked &other) : value(other.value) { ++copies; }
Tracked::~Tracked() {}

static int trap() {
  int values[4] = {1, 2, 3, 4};
  const Stats stats = {0};
  int result = stats.storedMethod(values, -1);
  // Not reached. The test expects a failure exit status.
  printf("not trapped: %d\n", result);
  return 0;
}

int main(int argc, char **argv) {
  if (argc > 1)
    return trap();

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

  // A const method reads the object, a method that is not const changes it.
  Stats counter = {5};
  const Stats &constCounter = counter;
  printf("Stats::sumMethod=%d\n", constCounter.sumMethod(ints, 4));
  // CHECK: Stats::sumMethod=15
  int refilled[3] = {1, 2, 3};
  counter.fillMethod(refilled, 2);
  printf("Stats::fillMethod=%d,%d,%d bias=%d\n", refilled[0], refilled[1],
         refilled[2], counter.bias);
  // CHECK: Stats::fillMethod=5,5,3 bias=7
  printf("Stats::weightedMethod=%d\n", constCounter.weightedMethod(ints, 4, 3));
  // CHECK: Stats::weightedMethod=37

  // A pointer that may escape, and a `restrict` pointer.
  Stats refiller = {6};
  const Stats &constRefiller = refiller;
  printf("Stats::storedMethod=%d\n", constRefiller.storedMethod(ints, 4));
  // CHECK: Stats::storedMethod=16
  int restricted[3] = {1, 2, 3};
  refiller.refillMethod(restricted, 2);
  printf("Stats::refillMethod=%d,%d,%d bias=%d\n", restricted[0],
         restricted[1], restricted[2], refiller.bias);
  // CHECK: Stats::refillMethod=6,6,3 bias=8

  // The const and the non-const overload.
  printf("Stats::both() const=%d\n", constCounter.both(ints, 4));
  // CHECK: Stats::both() const=107
  printf("Stats::both()=%d\n", counter.both(ints, 4));
  // CHECK: Stats::both()=208
  printf("bias=%d\n", counter.bias);
  // CHECK: bias=8

  // Overloaded instance methods, and the instance overload next to a static
  // overload.
  printf("Stats::count(const int *)=%d\n", constCounter.count(ints, 4));
  // CHECK: Stats::count(const int *)=4
  printf("Stats::count(const long long *)=%d\n", constCounter.count(longs, 3));
  // CHECK: Stats::count(const long long *)=-3
  printf("Stats::mixed(const long long *)=%d\n", constCounter.mixed(longs, 3));
  // CHECK: Stats::mixed(const long long *)=11

  // An object of a class that is not trivially copyable is not copied.
  Tracked tracked(9);
  const Tracked &constTracked = tracked;
  printf("Tracked::sumMethod=%d\n", constTracked.sumMethod(ints, 4));
  // CHECK: Tracked::sumMethod=19
  int trackedFilled[2] = {0, 0};
  tracked.fillMethod(trackedFilled, 2);
  printf("Tracked::fillMethod=%d,%d value=%d\n", trackedFilled[0],
         trackedFilled[1], tracked.value);
  // CHECK: Tracked::fillMethod=9,9 value=11
  printf("Tracked::copies=%d\n", Tracked::copies);
  // CHECK: Tracked::copies=0

  // Swift callers.
  printf("Stats::sumFromSwift=%d\n", Stats::sumFromSwift(4));
  // CHECK: Stats::sumFromSwift=13110
  printf("Stats::sumMethodFromSwift=%d\n", constCounter.sumMethodFromSwift(4));
  // CHECK: Stats::sumMethodFromSwift=3908

  return 0;
}
