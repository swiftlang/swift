// A C++ program calls the functions of std-span.h, which take a `std::span`
// and are implemented by safe `@cxx @implementation` functions.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -std=c++20 \
// RUN:   -fexperimental-bounds-safety-attributes \
// RUN:   -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/std-span-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name SafeFFImplStdSpanExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -Xcc -std=c++20 \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/std-span-execution-main.o \
// RUN:   %S/Inputs/std-span-execution.swift \
// RUN:   -o %t/std-span-execution
// RUN: %target-codesign %t/std-span-execution
// RUN: %target-run %t/std-span-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl
// REQUIRES: std_span

#include <stdio.h>
#include <vector>

#include "std-span.h"

int Circle::area(ConstSpanOfInt s NOESCAPE) const {
  return 3000 + static_cast<int>(s.size());
}

int main() {
  int ints[4] = {1, 2, 3, 4};
  std::vector<int> vector = {10, 20, 30};

  // A span of an array, of a vector, and of a part of one.
  printf("sumSpan=%d,%d,%d\n", sumSpan(ints), sumSpan(vector),
         sumSpan(ConstSpanOfInt(ints).subspan(1, 2)));
  // CHECK: sumSpan=10,60,5

  // An empty span: without a pointer, and with one.
  printf("sumSpan(empty)=%d,%d,%d\n", sumSpan(ConstSpanOfInt()),
         sumSpan(ConstSpanOfInt(ints, 0)),
         sumSpan(ConstSpanOfInt(vector).subspan(3)));
  // CHECK: sumSpan(empty)=0,0,0

  // Elements that are not const are written to.
  int filled[4] = {0, 0, 0, 0};
  fillSpan(SpanOfInt(filled).first(3), 7);
  fillSpan(SpanOfInt(), 9);
  printf("fillSpan=%d,%d,%d,%d\n", filled[0], filled[1], filled[2], filled[3]);
  // CHECK: fillSpan=7,7,7,0

  printf("countSpan=%d\n", countSpan(vector));
  // CHECK: countSpan=3

  // Two spans, which may overlap: the elements are copied one by one.
  copySpan(SpanOfInt(filled).first(2), ConstSpanOfInt(ints).last(2));
  printf("copySpan=%d,%d,%d,%d\n", filled[0], filled[1], filled[2], filled[3]);
  // CHECK: copySpan=3,4,7,0
  int overlapping[4] = {1, 2, 3, 4};
  copySpan(SpanOfInt(overlapping).subspan(1),
           ConstSpanOfInt(overlapping).first(3));
  printf("copySpan(overlapping)=%d,%d,%d,%d\n", overlapping[0], overlapping[1],
         overlapping[2], overlapping[3]);
  // CHECK: copySpan(overlapping)=1,1,1,1

  // Next to a counted pointer, to a reference, and to a span that may escape.
  printf("dotProduct=%d\n", dotProduct(ints, vector.data(), 3));
  // CHECK: dotProduct=140
  int result = 100;
  sumInto(ints, result);
  printf("sumInto=%d\n", result);
  // CHECK: sumInto=110
  printf("sumKept=%d\n", sumKept(vector, ints));
  // CHECK: sumKept=310

  // Other elements.
  Pair pairs[2] = {{1, 2}, {3, 4}};
  swapPairs(pairs);
  printf("swapPairs=%d,%d,%d,%d\n", pairs[0].first, pairs[0].second,
         pairs[1].first, pairs[1].second);
  // CHECK: swapPairs=2,1,4,3
  IntBox boxes[2] = {{5}, {6}};
  printf("sumBoxes=%d\n", sumBoxes(boxes));
  // CHECK: sumBoxes=11
  const int *pointers[3] = {ints, nullptr, ints + 1};
  printf("countNonNull=%d\n", countNonNull(pointers));
  // CHECK: countNonNull=2

  // A fixed extent.
  printf("sumFour=%d\n", sumFour(ConstSpanOfFourInts(ints)));
  // CHECK: sumFour=10
  int four[4] = {9, 9, 9, 9};
  fillFour(SpanOfFourInts(four));
  printf("fillFour=%d,%d,%d,%d\n", four[0], four[1], four[2], four[3]);
  // CHECK: fillFour=0,1,2,3

  // A type alias in a namespace, and one of an alias template.
  printf("Maths::sum=%d sumView=%d\n", Maths::sum(ints), sumView(vector));
  // CHECK: Maths::sum=1010 sumView=60

  // Overloads.
  printf("pick=%d,%d\n", pick(ConstSpanOfInt(ints)), pick(SpanOfInt(ints)));
  // CHECK: pick=1,2

  // Methods of a value type.
  Accumulator accumulator = {50};
  const Accumulator &constAccumulator = accumulator;
  printf("Accumulator::count=%d\n", Accumulator::count(vector));
  // CHECK: Accumulator::count=3
  printf("Accumulator::sum=%d\n", constAccumulator.sum(ints));
  // CHECK: Accumulator::sum=60
  accumulator.add(vector);
  printf("Accumulator::add=%d\n", accumulator.total);
  // CHECK: Accumulator::add=110

  // Methods of a foreign reference type. The virtual one is dispatched: to
  // the Swift implementation, its Swift override, and an override in C++.
  Shape shape;
  shape.sides = 5;
  Square square;
  Circle circle;
  Shape *shapes[3] = {&shape, &square, &circle};
  printf("Shape::area=%d,%d,%d\n", shapes[0]->area(ints), shapes[1]->area(ints),
         shapes[2]->area(ints));
  // CHECK: Shape::area=15,410,3004
  printf("Shape::scaled=%d\n", shape.scaled(ints));
  // CHECK: Shape::scaled=50

  // Swift callers: of safe functions, and of the virtual method.
  printf("spansFromSwift=%d\n", spansFromSwift(4));
  // CHECK: spansFromSwift=71010410
  printf("callArea=%d,%d,%d\n", callArea(&shape, ints), callArea(&square, ints),
         callArea(&circle, ints));
  // CHECK: callArea=15,410,3004

  return 0;
}
