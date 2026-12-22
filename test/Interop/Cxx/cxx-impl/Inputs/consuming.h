#ifndef TEST_INTEROP_CXX_CXX_IMPL_CONSUMING_H
#define TEST_INTEROP_CXX_CXX_IMPL_CONSUMING_H

// A copyable class without a move constructor, so moving it copies it. The
// execution test counts its live objects and copies.
struct Tracked {
  int value;
  Tracked(int v);
  Tracked(const Tracked &other);
  ~Tracked();
  static int liveCount;
  static int copyCount;
};

// A copyable class with a move constructor.
struct Movable {
  int value;
  Movable(int v);
  Movable(const Movable &other);
  Movable(Movable &&other);
  ~Movable();
  static int liveCount;
  static int moveCount;
};

// A move-only class, which imports as `~Copyable`.
struct MoveOnly {
  int value;
  MoveOnly(int v);
  MoveOnly(MoveOnly &&other) noexcept;
  MoveOnly(const MoveOnly &) = delete;
  ~MoveOnly();
  static int liveCount;
  static int moveCount;
};

// A class with a method that takes a move-only class.
struct Adder {
  int base;
  int addsConsumed(MoveOnly m) const;
};

// A move-only class whose objects point at themselves, so the execution test
// can detect a move that skips the move constructor.
struct SelfRef {
  int value;
  SelfRef *self;
  SelfRef(int v);
  SelfRef(SelfRef &&other);
  SelfRef(const SelfRef &) = delete;
  ~SelfRef();
  int get() const;
  static int liveCount;
  static int brokenCount;
};

// Classes that are imported as copyable or movable but that C++ cannot
// initialize from an rvalue, so they cannot be consumed.

struct DeletedMove {
  int value;
  DeletedMove(const DeletedMove &other);
  DeletedMove(DeletedMove &&other) = delete;
  ~DeletedMove();
};

struct ExplicitCopy {
  int value;
  explicit ExplicitCopy(const ExplicitCopy &other);
  ~ExplicitCopy();
};

struct NonConstCopy {
  int value;
  NonConstCopy(NonConstCopy &other);
  ~NonConstCopy();
};

struct ExplicitMove {
  int value;
  explicit ExplicitMove(ExplicitMove &&other);
  ExplicitMove(const ExplicitMove &) = delete;
  ~ExplicitMove();
};

// Non-escapable classes, which cannot be consumed yet unless they are trivial.

struct __attribute__((swift_attr("~Escapable"))) NonEscapable {
  const int *p;
  NonEscapable(const NonEscapable &other);
  ~NonEscapable();
  int get() const;
};

struct __attribute__((swift_attr("~Escapable"))) NonEscapableMoveOnly {
  const int *p;
  NonEscapableMoveOnly(NonEscapableMoveOnly &&other) noexcept;
  NonEscapableMoveOnly(const NonEscapableMoveOnly &) = delete;
  ~NonEscapableMoveOnly();
  int get() const;
};

struct __attribute__((swift_attr("~Escapable"))) NonEscapableTrivial {
  const int *p;
  int get() const;
};

// Implementations spelled `consuming`.

int consumesTracked(Tracked t);
int consumesMovable(Movable m);
int consumesMoveOnly(MoveOnly m);
int mutatesConsumedMoveOnly(MoveOnly m);
int sinksConsumedMoveOnly(MoveOnly m);
int consumesNonEscapableTrivial(NonEscapableTrivial n);
void storesConsumedMoveOnly(MoveOnly m);
int storedMoveOnlyValue();
void dropStoredMoveOnly();
int consumesSelfRefGenerically(SelfRef s);
int relocatesSelfRef(SelfRef s);
SelfRef passesThroughSelfRef(SelfRef s);
int chainsSelfRef(SelfRef s);
int chainedSelfRef(SelfRef s);

// Defined in C++ by the execution test.
void sinkMoveOnly(MoveOnly m);

// Move-checker diagnostics.

int consumesMoveOnlyTwice(MoveOnly m);
int usesMoveOnlyAfterConsume(MoveOnly m);
int reassignsConsumedMoveOnly(MoveOnly m);

// Implementations with default ownership.

int takesDeletedMove(DeletedMove d);
int takesNonEscapable(NonEscapable n);

// Rejected implementations.

int takesTrackedBorrowing(Tracked t);
int takesMoveOnlyBorrowing(MoveOnly m);
int takesTrackedOwned(Tracked t);
int takesMoveOnlyOwned(MoveOnly m);
int consumesDeletedMove(DeletedMove d);
int consumesExplicitCopy(ExplicitCopy e);
int consumesNonConstCopy(NonConstCopy n);
int consumesExplicitMove(ExplicitMove e);
int consumesNonEscapable(NonEscapable n);
int consumesNonEscapableMoveOnly(NonEscapableMoveOnly n);
int readsTrackedConsuming(const Tracked &t);
int readsMoveOnlyConsuming(const MoveOnly &m);

#endif
