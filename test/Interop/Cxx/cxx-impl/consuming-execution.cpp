// A C++ program calls functions that Swift implements with `consuming`
// parameters of non-trivial C++ class types, and checks the number of moves,
// copies and live objects. Swift may move values differently when optimizing,
// so the test runs with and without optimizations.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/consuming-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -module-name ConsumingExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/consuming-execution-main.o \
// RUN:   %S/Inputs/consuming-execution.swift \
// RUN:   -o %t/consuming-execution
// RUN: %target-codesign %t/consuming-execution
// RUN: %target-run %t/consuming-execution | %FileCheck %s
// RUN: %target-interop-build-swift -O \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -module-name ConsumingExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/consuming-execution-main.o \
// RUN:   %S/Inputs/consuming-execution.swift \
// RUN:   -o %t/consuming-execution-O
// RUN: %target-codesign %t/consuming-execution-O
// RUN: %target-run %t/consuming-execution-O | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation

// FIXME: Under SIL opaque values the @in_cxx argument is an object, but the
// prolog passes it by address to the synthesized move function, which crashes
// SILGen.
// XFAIL: swift_test_mode_optimize_none_with_opaque_values

#include <stdio.h>

#include "consuming.h"

int Tracked::liveCount = 0;
int Tracked::copyCount = 0;
Tracked::Tracked(int v) : value(v) { ++liveCount; }
Tracked::Tracked(const Tracked &other) : value(other.value) {
  ++liveCount;
  ++copyCount;
}
Tracked::~Tracked() {
  --liveCount;
  value = -1;
}

int Movable::liveCount = 0;
int Movable::moveCount = 0;
Movable::Movable(int v) : value(v) { ++liveCount; }
Movable::Movable(const Movable &other) : value(other.value) { ++liveCount; }
Movable::Movable(Movable &&other) : value(other.value) {
  other.value = -1;
  ++liveCount;
  ++moveCount;
}
Movable::~Movable() { --liveCount; }

int MoveOnly::liveCount = 0;
int MoveOnly::moveCount = 0;
MoveOnly::MoveOnly(int v) : value(v) { ++liveCount; }
MoveOnly::MoveOnly(MoveOnly &&other) noexcept : value(other.value) {
  other.value = -1;
  ++liveCount;
  ++moveCount;
}
MoveOnly::~MoveOnly() { --liveCount; }

void sinkMoveOnly(MoveOnly m) { printf("sinkMoveOnly: %d\n", m.value); }

int SelfRef::liveCount = 0;
int SelfRef::brokenCount = 0;
SelfRef::SelfRef(int v) : value(v), self(this) { ++liveCount; }
SelfRef::SelfRef(SelfRef &&other) : value(other.value), self(this) {
  if (other.self != &other)
    ++brokenCount;
  other.value = -1;
  ++liveCount;
}
SelfRef::~SelfRef() {
  if (self != this)
    ++brokenCount;
  self = nullptr;
  --liveCount;
}
int SelfRef::get() const {
  if (self != this)
    ++brokenCount;
  return value;
}

int main() {
  {
    // The prolog moves the argument into the parameter. The optimizer can
    // remove that move under the Microsoft ABI, where the callee owns the
    // argument, so the checks below accept one move or copy less.
    int read = consumesMoveOnly(MoveOnly(3));
    // CHECK: consumesMoveOnly: 3 moves={{[01]}} live=0
    printf("consumesMoveOnly: %d moves=%d live=%d\n", read,
           MoveOnly::moveCount, MoveOnly::liveCount);
    int mutated = mutatesConsumedMoveOnly(MoveOnly(4));
    // CHECK-NEXT: mutatesConsumedMoveOnly: 5 live=0
    printf("mutatesConsumedMoveOnly: %d live=%d\n", mutated,
           MoveOnly::liveCount);
    // CHECK-NEXT: sinkMoveOnly: 6
    int sunk = sinksConsumedMoveOnly(MoveOnly(6));
    // CHECK-NEXT: sinksConsumedMoveOnly: 6 live=0
    printf("sinksConsumedMoveOnly: %d live=%d\n", sunk, MoveOnly::liveCount);
    storesConsumedMoveOnly(MoveOnly(7));
    // CHECK-NEXT: storesConsumedMoveOnly: stored=7 live=1
    printf("storesConsumedMoveOnly: stored=%d live=%d\n",
           storedMoveOnlyValue(), MoveOnly::liveCount);
    dropStoredMoveOnly();
    // CHECK-NEXT: dropStoredMoveOnly: live=0
    printf("dropStoredMoveOnly: live=%d\n", MoveOnly::liveCount);
    Adder adder{100};
    int added = adder.addsConsumed(MoveOnly(8));
    // CHECK-NEXT: addsConsumed: 108 live=0
    printf("addsConsumed: %d live=%d\n", added, MoveOnly::liveCount);
  }

  {
    // C++ copies `t` into the argument temporary. Tracked has no move
    // constructor, so the prolog copies the temporary into the parameter.
    Tracked t(8);
    int result = consumesTracked(t);
    // CHECK-NEXT: consumesTracked: 8 copies={{[12]}} original=8
    printf("consumesTracked: %d copies=%d original=%d\n", result,
           Tracked::copyCount, t.value);
  }
  // CHECK-NEXT: tracked live=0
  printf("tracked live=%d\n", Tracked::liveCount);

  {
    // C++ copies `m` into the argument temporary, and the prolog moves the
    // temporary into the parameter.
    Movable m(9);
    int result = consumesMovable(m);
    // CHECK-NEXT: consumesMovable: 9 moves={{[01]}} original=9
    printf("consumesMovable: %d moves=%d original=%d\n", result,
           Movable::moveCount, m.value);
  }
  // CHECK-NEXT: movable live=0
  printf("movable live=%d\n", Movable::liveCount);

  {
    // Swift moves a SelfRef only with its move constructor, in generic code,
    // through pointers, as a result and as an argument.
    int generic = consumesSelfRefGenerically(SelfRef(1));
    int relocated = relocatesSelfRef(SelfRef(2));
    SelfRef passed = passesThroughSelfRef(SelfRef(3));
    int chained = chainsSelfRef(SelfRef(4));
    // CHECK-NEXT: SelfRef: generic=1 relocated=2 passed=3 chained=104
    printf("SelfRef: generic=%d relocated=%d passed=%d chained=%d\n", generic,
           relocated, passed.get(), chained);
  }
  // CHECK-NEXT: SelfRef live=0 broken=0
  printf("SelfRef live=%d broken=%d\n", SelfRef::liveCount,
         SelfRef::brokenCount);

  return 0;
}
