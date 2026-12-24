// A C++ program calls functions and methods that Swift implements with
// `consuming` rvalue reference parameters and `self`, and checks the caller's
// object, the moves, the copies and the live objects. Optimizations may change
// the moves, so the test runs with and without them.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/rvalue-references-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -module-name RValueReferencesExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/rvalue-references-execution-main.o \
// RUN:   %S/Inputs/rvalue-references-execution.swift \
// RUN:   -o %t/rvalue-references-execution
// RUN: %target-codesign %t/rvalue-references-execution
// RUN: %target-run %t/rvalue-references-execution | %FileCheck %s
// RUN: %target-interop-build-swift -O \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -module-name RValueReferencesExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/rvalue-references-execution-main.o \
// RUN:   %S/Inputs/rvalue-references-execution.swift \
// RUN:   -o %t/rvalue-references-execution-O
// RUN: %target-codesign %t/rvalue-references-execution-O
// RUN: %target-run %t/rvalue-references-execution-O | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation

// FIXME: Under SIL opaque values the @in_cxx argument is an object, but the
// prolog passes it by address to the synthesized move function, which crashes
// SILGen.
// XFAIL: swift_test_mode_optimize_none_with_opaque_values

#include <stdio.h>

#include "rvalue-references.h"

int Movable::liveCount = 0;
int Movable::moveCount = 0;
int Movable::copyCount = 0;
Movable::Movable(int v) : value(v) { ++liveCount; }
Movable::Movable(const Movable &other) : value(other.value) {
  ++liveCount;
  ++copyCount;
}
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

int Widget::liveCount = 0;
int Widget::moveCount = 0;
Widget::Widget(int v) : value(v) { ++liveCount; }
Widget::Widget(const Widget &other) : value(other.value) { ++liveCount; }
Widget::Widget(Widget &&other) : value(other.value) {
  other.value = -1;
  ++liveCount;
  ++moveCount;
}
Widget::~Widget() { --liveCount; }

void SinkBase::anchor() {}

static Movable *sunkMovable = nullptr;
static MoveOnly *sunkMoveOnly = nullptr;
static Widget *sunkWidget = nullptr;

int sinkMovable(Movable &&m) {
  delete sunkMovable;
  sunkMovable = new Movable(static_cast<Movable &&>(m));
  return sunkMovable->value;
}
int sinkMoveOnly(MoveOnly &&m) {
  delete sunkMoveOnly;
  sunkMoveOnly = new MoveOnly(static_cast<MoveOnly &&>(m));
  return sunkMoveOnly->value;
}
int sinkWidget(Widget &&w) {
  delete sunkWidget;
  sunkWidget = new Widget(static_cast<Widget &&>(w));
  return sunkWidget->value;
}

static void dropSunk() {
  delete sunkMovable;
  sunkMovable = nullptr;
  delete sunkMoveOnly;
  sunkMoveOnly = nullptr;
  delete sunkWidget;
  sunkWidget = nullptr;
}

static Movable *callersMovable = nullptr;
void pokeCallersMovable() { callersMovable->value = 42; }

// Passes a `Movable` with value 1 as an rvalue `m` to `call`, and prints the
// result, `m` after the call, the moves and copies, and the live objects once
// `m` and everything the call stored are destroyed.
#define MOVABLE_ROW(name, call)                                                \
  do {                                                                         \
    Movable::moveCount = Movable::copyCount = 0;                               \
    int result, after;                                                         \
    {                                                                          \
      Movable m(1);                                                            \
      callersMovable = &m;                                                     \
      result = (call);                                                         \
      after = m.value;                                                         \
    }                                                                          \
    dropSunk();                                                                \
    dropStoredMovable();                                                       \
    printf("%s: %d caller=%d moves=%d copies=%d live=%d\n", name, result,      \
           after, Movable::moveCount, Movable::copyCount, Movable::liveCount); \
  } while (0)

#define MOVE_ONLY_ROW(name, call)                                              \
  do {                                                                         \
    MoveOnly::moveCount = 0;                                                   \
    int result, after;                                                         \
    {                                                                          \
      MoveOnly m(1);                                                           \
      result = (call);                                                         \
      after = m.value;                                                         \
    }                                                                          \
    dropSunk();                                                                \
    printf("%s: %d caller=%d moves=%d live=%d\n", name, result, after,         \
           MoveOnly::moveCount, MoveOnly::liveCount);                          \
  } while (0)

#define WIDGET_ROW(name, call)                                                 \
  do {                                                                         \
    Widget::moveCount = 0;                                                     \
    int result, after;                                                         \
    {                                                                          \
      Widget w(1);                                                             \
      result = (call);                                                         \
      after = w.value;                                                         \
    }                                                                          \
    dropSunk();                                                                \
    printf("%s: %d caller=%d moves=%d live=%d\n", name, result, after,         \
           Widget::moveCount, Widget::liveCount);                              \
  } while (0)

int main() {
  // The prolog moves the argument into the parameter, so the caller's object
  // is moved from even when the implementation only reads it, and does not
  // see what the implementation writes.
  MOVABLE_ROW("readsMovable", readsMovable(static_cast<Movable &&>(m)));
  // CHECK: readsMovable: 1 caller=-1 moves=1 copies=0 live=0
  MOVABLE_ROW("mutatesMovable", mutatesMovable(static_cast<Movable &&>(m)));
  // CHECK-NEXT: mutatesMovable: 11 caller=-1 moves=1 copies=0 live=0
  MOVABLE_ROW("storesMovable", storesMovable(static_cast<Movable &&>(m)));
  // CHECK-NEXT: storesMovable: 1 caller=-1 moves={{[0-9]+}} copies=0 live=0
  MOVABLE_ROW("forwardsMovable", forwardsMovable(static_cast<Movable &&>(m)));
  // CHECK-NEXT: forwardsMovable: 1 caller=-1 moves={{[0-9]+}} copies=0 live=0
  MOVABLE_ROW("forwardsMovableIf(false)",
              forwardsMovableIf(static_cast<Movable &&>(m), false));
  // CHECK-NEXT: forwardsMovableIf(false): 1 caller=-1 moves=1 copies=0 live=0
  MOVABLE_ROW("forwardsMovableIf(true)",
              forwardsMovableIf(static_cast<Movable &&>(m), true));
  // CHECK-NEXT: forwardsMovableIf(true): 1 caller=-1 moves={{[0-9]+}} copies=0 live=0

  // The implementation reads its own object, which the caller cannot write.
  MOVABLE_ROW("readsMovableAroundPoke",
              readsMovableAroundPoke(static_cast<Movable &&>(m)));
  // CHECK-NEXT: readsMovableAroundPoke: 101 caller=42 moves=1 copies=0 live=0

  // A `const T &&` is borrowed.
  MOVABLE_ROW("readsConstMovable",
              readsConstMovable(static_cast<const Movable &&>(m)));
  // CHECK-NEXT: readsConstMovable: 1 caller=1 moves=0 copies=0 live=0

  // The label tells the overloads apart.
  MOVABLE_ROW("overloaded(const Movable &)", overloaded(m));
  // CHECK-NEXT: overloaded(const Movable &): 1 caller=1 moves=0 copies=0 live=0
  MOVABLE_ROW("overloaded(Movable &&)", overloaded(static_cast<Movable &&>(m)));
  // CHECK-NEXT: overloaded(Movable &&): 2 caller=-1 moves=1 copies=0 live=0

  MOVE_ONLY_ROW("readsMoveOnly", readsMoveOnly(static_cast<MoveOnly &&>(m)));
  // CHECK-NEXT: readsMoveOnly: 1 caller=-1 moves=1 live=0
  MOVE_ONLY_ROW("forwardsMoveOnly",
                forwardsMoveOnly(static_cast<MoveOnly &&>(m)));
  // CHECK-NEXT: forwardsMoveOnly: 1 caller=-1 moves={{[0-9]+}} live=0
  MOVE_ONLY_ROW("MoveOnly::readsThis",
                static_cast<MoveOnly &&>(m).readsThis());
  // CHECK-NEXT: MoveOnly::readsThis: 1 caller=-1 moves=1 live=0

  {
    Movable a(2);
    MoveOnly b(3);
    int result =
        readsTwo(static_cast<Movable &&>(a), static_cast<MoveOnly &&>(b));
    // CHECK-NEXT: readsTwo: 23 a=-1 b=-1
    printf("readsTwo: %d a=%d b=%d\n", result, a.value, b.value);
  }
  // CHECK-NEXT: readsTwo: live=0 0
  printf("readsTwo: live=%d %d\n", Movable::liveCount, MoveOnly::liveCount);

  // A trivial argument is copied, or moved if its class is move-only.
  {
    int x = 1;
    int result = incrementsInt(static_cast<int &&>(x));
    // CHECK-NEXT: incrementsInt: 2 caller=1
    printf("incrementsInt: %d caller=%d\n", result, x);
    Trivial t{1};
    result = incrementsTrivial(static_cast<Trivial &&>(t));
    // CHECK-NEXT: incrementsTrivial: 2 caller=1
    printf("incrementsTrivial: %d caller=%d\n", result, t.value);
    result = static_cast<Trivial &&>(t).readsThis();
    // CHECK-NEXT: Trivial::readsThis: 2 caller=1
    printf("Trivial::readsThis: %d caller=%d\n", result, t.value);
    TrivialMoveOnly m(1);
    result = incrementsTrivialMoveOnly(static_cast<TrivialMoveOnly &&>(m));
    // CHECK-NEXT: incrementsTrivialMoveOnly: 2 caller=1
    printf("incrementsTrivialMoveOnly: %d caller=%d\n", result, m.value);
    result = static_cast<TrivialMoveOnly &&>(m).incrementsThis();
    // CHECK-NEXT: TrivialMoveOnly::incrementsThis: 2 caller=1
    printf("TrivialMoveOnly::incrementsThis: %d caller=%d\n", result, m.value);
    int pointee = 7;
    int *p = &pointee;
    result = clearsPointer(static_cast<int *&&>(p));
    // CHECK-NEXT: clearsPointer: 7 caller=pointee
    printf("clearsPointer: %d caller=%s\n", result,
           p == &pointee ? "pointee" : "changed");
    const int c = 3;
    result = readsConstInt(static_cast<const int &&>(c));
    // CHECK-NEXT: readsConstInt: 3
    printf("readsConstInt: %d\n", result);
  }

  // The `this` of a non-const `&&` method is moved into `self`. That of a
  // `const &&` method is used in place.
  WIDGET_ROW("Widget::readsThis", static_cast<Widget &&>(w).readsThis());
  // CHECK-NEXT: Widget::readsThis: 1 caller=-1 moves=1 live=0
  WIDGET_ROW("Widget::mutatesThis", static_cast<Widget &&>(w).mutatesThis());
  // CHECK-NEXT: Widget::mutatesThis: 11 caller=-1 moves=1 live=0
  WIDGET_ROW("Widget::forwardsThis", static_cast<Widget &&>(w).forwardsThis());
  // CHECK-NEXT: Widget::forwardsThis: 1 caller=-1 moves={{[0-9]+}} live=0
  WIDGET_ROW("Widget::readsConstThis",
             static_cast<Widget &&>(w).readsConstThis());
  // CHECK-NEXT: Widget::readsConstThis: 1 caller=1 moves=0 live=0
  WIDGET_ROW("Widget::get() const &", w.get());
  // CHECK-NEXT: Widget::get() const &: 1 caller=1 moves=0 live=0
  WIDGET_ROW("Widget::get() &&", static_cast<Widget &&>(w).get());
  // CHECK-NEXT: Widget::get() &&: 100 caller=-1 moves=1 live=0

  {
    Widget w(1);
    MOVABLE_ROW("Widget::addsMovable",
                w.addsMovable(static_cast<Movable &&>(m)));
    // CHECK-NEXT: Widget::addsMovable: 2 caller=-1 moves=1 copies=0 live=0
    // CHECK-NEXT: Widget::addsMovable: widget=2
    printf("Widget::addsMovable: widget=%d\n", w.value);
  }

  // A virtual method.
  {
    SinkBase base;
    base.base = 3;
    SinkDerived derived;
    derived.base = 4;
    SinkBase &toBase = base;
    SinkBase &toDerived = derived;
    MOVABLE_ROW("SinkBase::sinks",
                toBase.sinks(static_cast<Movable &&>(m)));
    // CHECK-NEXT: SinkBase::sinks: 4 caller=-1 moves=1 copies=0 live=0
    MOVABLE_ROW("SinkDerived::sinks",
                toDerived.sinks(static_cast<Movable &&>(m)));
    // CHECK-NEXT: SinkDerived::sinks: 41 caller=-1 moves={{[0-9]+}} copies=0 live=0
  }

  return 0;
}
