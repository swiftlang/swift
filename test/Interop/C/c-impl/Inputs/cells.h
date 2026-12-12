#ifndef TEST_INTEROP_C_C_IMPL_CELLS_H
#define TEST_INTEROP_C_C_IMPL_CELLS_H

#include <ptrcheck.h>
#include <swift/bridging>

// `__single` pointers that cannot be null, implemented as
// `borrowing MutableCell<T>` (`T *`) and `borrowing Cell<T>` (`const T *`).

// Aliasing pointers and storage the body reaches otherwise.

int observe(int *__single _Nonnull a, int *__single _Nonnull b);
int readTwice(const int *__single _Nonnull a, int *__single _Nonnull b);

extern int global;
int observeGlobal(int *__single _Nonnull x);
int readGlobal(const int *__single _Nonnull x);

extern int *_Nullable bumpTarget;
void bump(void);
int readAroundCallback(const int *__single _Nonnull x);
int writeAroundCallback(int *__single _Nonnull x);

// A struct and a pointer slot.

struct Point {
  int x;
  int y;
};

void moveBy(struct Point *__single _Nonnull p, int dx, int dy);
void reseat(int *_Nullable *__single _Nonnull p, int *_Nullable to);

// A `MutableCell` spells the `__single` pointer and the pointer itself: one
// implementation.

int pick(int *__single _Nonnull x);

// An implementation without a cell.

void fill(int *_Nonnull p, int n, int value);

// Rejected: a `MutableCell` that is not `borrowing`.

void consumingCell(int *__single _Nonnull x);

// Rejected: a `MutableCell` or `Cell` that does not spell the parameter.

void cellForNullable(int *__single _Nullable x);
void cellForPointer(int *_Nonnull x);
void mutableCellForConst(const int *__single _Nonnull x);
void cellForMutable(int *__single _Nonnull x);
void cellForValue(int x);
void cellWrongPointee(int *__single _Nonnull x);

struct SWIFT_IMMORTAL_REFERENCE Node {
  int value;
};

void cellForNode(struct Node *__single _Nonnull n);

// Rejected without `@unsafe`: a cell next to a parameter of foreign reference
// type.

// expected-note@+1{{'x' declared as a '__single' pointer here}}
int takesNode(int *__single _Nonnull x, struct Node *_Nonnull n);

#endif
