#ifndef TEST_INTEROP_CXX_SAFE_FF_IMPL_NAMESPACES_H
#define TEST_INTEROP_CXX_SAFE_FF_IMPL_NAMESPACES_H

#define COUNTED_BY(n) __attribute__((__counted_by__(n)))
#define NOESCAPE __attribute__((noescape))

// The name of a member of the namespaces below, at the top level.

int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

namespace Outer {

int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
void fill(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, int value);

// A pointer that may escape.

int stored(const int *_Nonnull COUNTED_BY(n) p, int n);

// Implemented under another Swift name.

int weighted(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, int weight);

// Overloads, one of them without a safe signature.

int total(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
long long total(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int total(int x);

namespace Inner {

int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int onlyInner(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

} // namespace Inner

inline namespace v1 {

int versioned(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

} // namespace v1

// Called from C++ to run Swift callers of the safe functions.

int sumFromSwift(int count);

// Not implemented by a static method.

int notStatic(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// Compared with the safe-interop signature.

// expected-note@+1{{'p' declared here}}
int mismatched(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'plain'}}
int plain(const int *_Nonnull p, int n);
inline int alreadyDefined(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                          int n) {
  return n;
}

// Two overloads with the same safe-interop signature. Their counts differ.

// expected-note@+1{{found this candidate}}
int sameSignature(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{found this candidate}}
int sameSignature(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, long long n);

// Implemented twice.

int twice(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

} // namespace Outer

// The namespace is reopened.

namespace Outer {

int reopened(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

} // namespace Outer

#endif
