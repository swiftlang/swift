#ifndef TEST_INTEROP_CXX_CXX_IMPL_CELLS_H
#define TEST_INTEROP_CXX_CXX_IMPL_CELLS_H

#include <ptrcheck.h>
#include <swift/bridging>

// Reference parameters implemented as `Ref<MutableCell<T>>` (`T &`) and
// `Ref<Cell<T>>` (`const T &`), `__single` pointers implemented the same way,
// and as an optional `Ref` when they may be null.

// Aliasing references and storage the body reaches otherwise.

int observe(int &a, int &b);
int readTwice(const int &a, int &b);

extern int global;
int observeGlobal(int &x);
int readGlobal(const int &x);

extern int *_Nullable bumpTarget;
void bump();
int readAroundCallback(const int &x);
int writeAroundCallback(int &x);

// Non-trivial and move-only referents.

struct Tracked {
  int value;
  Tracked(int v);
  Tracked(const Tracked &other);
  ~Tracked();
};

int readTracked(const Tracked &t);
int readTrackedRvalue(const Tracked &&t);
void bumpTracked(Tracked &t);
void assignTracked(Tracked &dst, const Tracked &src);

struct MoveOnly {
  int value;
  MoveOnly(int v);
  MoveOnly(MoveOnly &&other);
  MoveOnly(const MoveOnly &) = delete;
  ~MoveOnly();
};

int readMoveOnly(const MoveOnly &m);
void bumpMoveOnly(MoveOnly &m);
void replaceMoveOnly(MoveOnly &m, int v);

// Pointer slots.

struct SWIFT_IMMORTAL_REFERENCE Node {
  int value;
};

void reseatPtr(int *_Nullable &p, int *_Nullable to);
int readThroughPtr(int *_Nonnull const &p);
void reseatNode(Node *_Nonnull &p, Node *_Nonnull to);

// `__single` pointers.

int observeSingle(int *__single _Nonnull a, int *__single _Nonnull b);
int readTwiceSingle(const int *__single _Nonnull a, int *__single _Nonnull b);
void bumpTrackedSingle(Tracked *__single _Nonnull t);
void reseatSingle(int *_Nullable *__single _Nonnull p, int *_Nullable to);

// `__single` pointers that may be null.

int readNullableSingle(const int *__single _Nullable p);
void bumpNullableSingle(int *__single _Nullable p);

// A typedef of the reference or of the `__single` pointer.

typedef int &IntRef;
typedef const int &ConstIntRef;
typedef int *__single _Nonnull IntSingle;

void bumpThroughTypedef(IntRef x);
int readThroughTypedef(ConstIntRef x);
void bumpSingleThroughTypedef(IntSingle x);

// A function pointer in a slot.

void reseatCallback(void (*_Nonnull &slot)(int), void (*_Nonnull to)(int));
void reseatCallbackSingle(void (*_Nonnull *__single _Nonnull slot)(int),
                          void (*_Nonnull to)(int));

// Methods, a namespace member and operators.

struct Counter {
  int count;
  static void reset(int &x);
  void addTo(int &x) const;
  void absorb(const int &x);
  static void resetSingle(int *__single _Nonnull x);
  void addToSingle(int *__single _Nonnull x) const;
};

namespace ns {
void increment(int &x);
} // namespace ns

struct Vector {
  int x;
  int y;
  Vector &operator+=(const Vector &rhs);
};

bool operator==(const Vector &a, const Vector &b);

// A `MutableCell` or a `Cell` picks the reference among overloads.

int pick(int &x);
int pick(int *_Nonnull x);

// expected-note@+1{{found this candidate}}
int project(int x);
// expected-note@+1{{found this candidate}}
int project(const int &x);

// A `MutableCell` spells the `__single` pointer and the pointer itself: one
// implementation.

int pickSingle(int *__single _Nonnull x);

// A `MutableCell` cannot tell a reference from a `__single` pointer.

// expected-note@+1{{found this candidate}}
int choose(int &x);
// expected-note@+1{{found this candidate}}
int choose(int *__single _Nonnull x);

// A lifetimebound reference: the `Cell` is the C++ referent.

struct SWIFT_NONESCAPABLE IntView {
  const int *_Nullable value;
};

IntView viewInt(const int &x [[clang::lifetimebound]]);

// A `Ref` with an ownership specifier.

int borrowingRef(const int &x);
void consumingRef(int &x);
void consumingSingle(int *__single _Nonnull x);

// Rejected: a `Ref` that does not spell the parameter.

void inoutRef(int &x);
void bareCell(int &x);
void refOfValue(const int &x);
void mutableCellForConstRef(const int &x);
void cellForRef(int &x);
void cellForValue(int x);
void mutableCellForPointer(int *_Nonnull x);
void cellWrongReferent(int &x);
void mutableCellForNodeRef(Node &n);
void cellForNodeRef(const Node &n);
void mutableCellForNullableSingle(int *__single _Nullable x);
void optionalRefForSingle(int *__single _Nonnull x);
void optionalRefForRef(int &x);
void mutableCellForConstSingle(const int *__single _Nonnull x);
void cellForSingle(int *__single _Nonnull x);
void mutableCellForNodeSingle(Node *__single _Nonnull n);
void mutableCellForFunctionRef(void (&f)(int));
void mutableCellForFunctionSingle(void (*__single _Nonnull f)(int));

// A cell next to an object of foreign reference type.

int takesNode(int &x, Node *_Nonnull n);

// Rejected without `@unsafe`, as without a cell: a reference spelled with the
// projection, and the `self` of a value type.

// expected-note@+1{{'b' declared as a C++ reference here}}
int mixedSpellings(int &a, int &b);

struct Rejections {
  int count;
  void addTo(int &x) const;
};

#endif
