#ifndef TEST_INTEROP_CXX_CXX_IMPL_RVALUE_REFERENCES_H
#define TEST_INTEROP_CXX_CXX_IMPL_RVALUE_REFERENCES_H

// A copyable class with a move constructor. The execution test counts its
// live objects, moves and copies.
struct Movable {
  int value;
  Movable(int v);
  Movable(const Movable &other);
  Movable(Movable &&other);
  ~Movable();
  static int liveCount;
  static int moveCount;
  static int copyCount;
};

// A move-only class, which imports as `~Copyable`.
struct MoveOnly {
  int value;
  MoveOnly(int v);
  MoveOnly(MoveOnly &&other) noexcept;
  MoveOnly(const MoveOnly &) = delete;
  ~MoveOnly();
  int readsThis() &&;
  static int liveCount;
  static int moveCount;
};

// A class that C++ cannot move.
struct NotMovable {
  int value;
  NotMovable(const NotMovable &other);
  NotMovable(NotMovable &&other) = delete;
  ~NotMovable();
  int readsThis() &&;
};

// Move-only classes that C++ moves trivially.

struct TrivialMoveOnly {
  int value;
  TrivialMoveOnly(int v) : value(v) {}
  TrivialMoveOnly(TrivialMoveOnly &&other) = default;
  TrivialMoveOnly(const TrivialMoveOnly &) = delete;
  int incrementsThis() &&;
};

struct ExplicitMoveOnly {
  int value;
  explicit ExplicitMoveOnly(ExplicitMoveOnly &&other) = default;
  ExplicitMoveOnly(const ExplicitMoveOnly &) = delete;
};

// Swift destroys a `Resource`, and the one in a `ResourceHolder`, with
// `destroyResource`.

struct __attribute__((swift_attr("~Copyable"),
                      swift_attr("destroy:destroyResource"))) Resource {
  int value;
  int readsThis() &&;
};
void destroyResource(Resource r);

struct ResourceHolder {
  Resource resource;
  int value;
};

// Non-escapable classes, which cannot be consumed yet unless they are trivial.

struct __attribute__((swift_attr("~Escapable"))) NonEscapable {
  const int *p;
  NonEscapable(const NonEscapable &other);
  ~NonEscapable();
  int get() const;
  int readsThis() &&;
};

struct __attribute__((swift_attr("~Escapable"))) NonEscapableTrivial {
  const int *p;
  int get() const;
  int readsThis() &&;
};

struct Trivial {
  int value;
  int readsThis() &&;
};

struct __attribute__((swift_attr("import_reference"),
                      swift_attr("retain:immortal"),
                      swift_attr("release:immortal"))) Object {
  int value;
  int readsThis() &&;
  int readsConsumingThis() &&;
};

// Defined in C++ by the execution test. The sinks move their argument into a
// global, and the poke writes 42 to the caller's argument.
int sinkMovable(Movable &&m);
int sinkMoveOnly(MoveOnly &&m);
void pokeCallersMovable();

// A `T &&` parameter is implemented by a `consuming` parameter.

int readsMovable(Movable &&m);
int mutatesMovable(Movable &&m);
int storesMovable(Movable &&m);
void dropStoredMovable();
int forwardsMovable(Movable &&m);
int forwardsMovableIf(Movable &&m, bool take);
int readsMovableAroundPoke(Movable &&m);
int readsMoveOnly(MoveOnly &&m);
int forwardsMoveOnly(MoveOnly &&m);
int readsTwo(Movable &&a, MoveOnly &&b);
int incrementsInt(int &&x);
int incrementsTrivial(Trivial &&t);
int incrementsTrivialMoveOnly(TrivialMoveOnly &&m);
int readsNonEscapableTrivial(NonEscapableTrivial &&n);
int clearsPointer(int *&&p);
int readsObject(Object &&o);
int readsConsumingObject(Object &&o);

// A `const T &&` parameter is implemented by a `borrowing` parameter.

int readsConstMovable(const Movable &&m);
int readsConstInt(const int &&x);
int readsConstNonEscapable(const NonEscapable &&n);
int readsConstCell(const Movable &&m);

// Overloads by the kind of reference, which import with different labels.

int overloaded(const Movable &m);
int overloaded(Movable &&m);
int lvalueOrRvalue(Movable &m);
int lvalueOrRvalue(Movable &&m);
int valueOrRvalue(Movable m);
int valueOrRvalue(Movable &&m);

// An explicit C++ name does not need the label, so it does not tell overloads
// of the same Swift signature apart.

int explicitlyNamed(Movable &&m);
// expected-note@+1{{found this candidate}}
int renamedValueOrRvalue(Movable m);
// expected-note@+1{{found this candidate}}
int renamedValueOrRvalue(Movable &&m);
// expected-note@+1{{found this candidate}}
int renamedConstOrRvalue(const Movable &m);
// expected-note@+1{{found this candidate}}
int renamedConstOrRvalue(Movable &&m);
int renamedLvalueOrRvalue(Movable &m);
int renamedLvalueOrRvalue(Movable &&m);

// An `&`/`&&` pair of methods imports as `pair()` and `pairConsuming()`.
struct Pair {
  int value;
  int pair() &;
  int pair() &&;
};

struct Widget {
  int value;
  Widget(int v);
  Widget(const Widget &other);
  Widget(Widget &&other);
  ~Widget();
  int readsThis() &&;
  int mutatesThis() &&;
  int forwardsThis() &&;
  int readsConstThis() const &&;
  int readsConstCellThis() const &&;
  int addsMovable(Movable &&m);
  int get() const &;
  int get() &&;
  static int liveCount;
  static int moveCount;
};

int sinkWidget(Widget &&w);

// Functions that import as instance methods, `Widget.readsPointer()` and
// `Widget.readsRvalue()`.
int widgetPointer(Widget *w)
    __attribute__((swift_name("Widget.readsPointer(self:)")));
int widgetRvalue(Widget &&w)
    __attribute__((swift_name("Widget.readsRvalue(self:)")));

// A virtual method with a `T &&` parameter. The key function stays in C++.
struct SinkBase {
  int base;
  virtual void anchor();
  virtual int sinks(Movable &&m);
};
struct SinkDerived : SinkBase {
  int sinks(Movable &&m) override;
};

// Rejected implementations.

int takesDefault(Movable &&m);
int takesBorrowing(Movable &&m);
int takesInout(Movable &&m);
int takesOwned(Movable &&m);
int takesNotMovable(NotMovable &&n);
int takesNonEscapable(NonEscapable &&n);
int takesExplicitMoveOnly(ExplicitMoveOnly &&m);
int takesResource(Resource &&r);
int takesResourceHolder(ResourceHolder &&h);
int takesCell(Movable &&m);
int takesConstCell(Movable &&m);
int readsConstMutableCell(const Movable &&m);
int takesWithoutLabel(Movable &&m);
int readsConstConsuming(const Movable &&m);
int readsConstDefault(const Movable &&m);
// expected-note@+1{{'m' declared as a C++ reference here}}
int readsConstWithoutUnsafe(const Movable &&m);
Movable &&returnsRvalueRef();

struct Rejections {
  int value;
  int defaultThis() &&;
  int mutatingThis() &&;
  int cellThis() &&;
  int mutableCellThis() &&;
  int consumingConstThis() const &&;
  int mutableCellConstThis() const &&;
  int consumingLvalueThis() &;
  int consumingThis();
  // expected-note@+1{{found this candidate}}
  int constPair() const &;
  // expected-note@+1{{found this candidate}}
  int constPair() const &&;
};

#endif
