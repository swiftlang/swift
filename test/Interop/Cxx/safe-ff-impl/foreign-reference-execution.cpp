// A C++ program calls the methods of the foreign reference types of
// foreign-reference.h, which are implemented by safe `@cxx @implementation`
// functions, and observes their effect on the objects and on the reference
// counts.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -fexperimental-bounds-safety-attributes \
// RUN:   -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/foreign-reference-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name SafeFFImplForeignReferenceExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/foreign-reference-execution-main.o \
// RUN:   %S/Inputs/foreign-reference-execution.swift \
// RUN:   -o %t/foreign-reference-execution
// RUN: %target-codesign %t/foreign-reference-execution
// RUN: %target-run %t/foreign-reference-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

#include <stdio.h>

#include "foreign-reference.h"

// Retains minus releases.
static int liveCounters = 0;
static int liveBases = 0;

void retainCounter(Counter *) { ++liveCounters; }
void releaseCounter(Counter *) { --liveCounters; }
void retainBase(Base *) { ++liveBases; }
void releaseBase(Base *) { --liveBases; }

int main() {
  int ints[4] = {1, 2, 3, 4};
  long long longs[3] = {10, 20, 30};

  // `self` is borrowed, so there is no net retain. A const method reads the
  // object, a method that is not const changes it.
  Counter counter{100};
  const Counter &constCounter = counter;
  printf("Counter::sum=%d live=%d\n", constCounter.sum(ints, 4), liveCounters);
  // CHECK: Counter::sum=110 live=0
  printf("Counter::sum(empty)=%d\n", constCounter.sum(ints, 0));
  // CHECK: Counter::sum(empty)=100
  counter.add(ints, 4);
  printf("Counter::add=%d live=%d\n", counter.value, liveCounters);
  // CHECK: Counter::add=110 live=0

  int filled[3] = {1, 2, 3};
  constCounter.fill(filled, 2);
  printf("Counter::fill=%d,%d,%d\n", filled[0], filled[1], filled[2]);
  // CHECK: Counter::fill=110,110,3

  printf("Counter::weighted=%d\n", constCounter.weighted(ints, 4, 3));
  // CHECK: Counter::weighted=140

  printf("Counter::total(const int *)=%d\n", constCounter.total(ints, 4));
  // CHECK: Counter::total(const int *)=1010
  printf("Counter::total(const long long *)=%lld\n",
         constCounter.total(longs, 3));
  // CHECK: Counter::total(const long long *)=2060

  // Objects of the class as parameters are borrowed too.
  Counter other{7};
  printf("Counter::join=%d live=%d\n", constCounter.join(ints, 4, &other),
         liveCounters);
  // CHECK: Counter::join=127 live=0
  printf("Counter::joinNullable=%d %d live=%d\n",
         constCounter.joinNullable(ints, 4, &other),
         constCounter.joinNullable(ints, 4, nullptr), liveCounters);
  // CHECK: Counter::joinNullable=7 -1 live=0
  printf("Counter::joinReference=%d live=%d\n",
         constCounter.joinReference(ints, 4, other), liveCounters);
  // CHECK: Counter::joinReference=117 live=0

  // A retained result is returned at +1.
  Counter *retained = counter.retained(ints, 4);
  printf("Counter::retained=%d live=%d\n", retained == &counter, liveCounters);
  // CHECK: Counter::retained=1 live=1
  releaseCounter(retained);

  Counter *null = counter.nullableRetained(ints, 0);
  printf("Counter::nullableRetained(null)=%d live=%d\n", null == nullptr,
         liveCounters);
  // CHECK: Counter::nullableRetained(null)=1 live=0

  Counter *nonNull = counter.nullableRetained(ints, 4);
  printf("Counter::nullableRetained=%d live=%d\n", nonNull == &counter,
         liveCounters);
  // CHECK: Counter::nullableRetained=1 live=1
  releaseCounter(nonNull);

  Counter *larger = Counter::larger(ints, 4, &other, &counter);
  printf("Counter::larger=%d live=%d\n", larger == &counter, liveCounters);
  // CHECK: Counter::larger=1 live=1
  releaseCounter(larger);
  printf("live=%d\n", liveCounters);
  // CHECK: live=0

  // An immortal foreign reference type.
  Singleton singleton{5};
  printf("Singleton::sum=%d itself=%d\n", singleton.sum(ints, 4),
         singleton.itself(ints, 4) == &singleton);
  // CHECK: Singleton::sum=15 itself=1

  // A method of the base class, called on an object of the derived class,
  // and a method of the derived class that calls it in Swift.
  Derived derived;
  derived.value = 50;
  printf("Base::inherited=%d live=%d\n", derived.inherited(ints, 4), liveBases);
  // CHECK: Base::inherited=60 live=0
  printf("Derived::own=%d live=%d\n", derived.own(ints, 4), liveBases);
  // CHECK: Derived::own=160 live=0

  // A method that hides a method of the base class.
  Base &base = derived;
  printf("Base::hiddenToo=%d Derived::hiddenToo=%d live=%d\n",
         base.hiddenToo(ints, 4), derived.hiddenToo(ints, 4), liveBases);
  // CHECK: Base::hiddenToo=1 Derived::hiddenToo=3 live=0
}
