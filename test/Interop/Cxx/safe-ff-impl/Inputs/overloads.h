#ifndef TEST_INTEROP_CXX_SAFE_FF_IMPL_OVERLOADS_H
#define TEST_INTEROP_CXX_SAFE_FF_IMPL_OVERLOADS_H

#define COUNTED_BY(n) __attribute__((__counted_by__(n)))
#define NOESCAPE __attribute__((noescape))

// Overloads by element type and by arity, and one without a safe signature.

int total(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
long long total(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int total(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, int scale);
int total(int x);

// By the constness of the pointee.

int touch(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int touch(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// By a parameter that is not transformed.

int scaled(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, int factor);
double scaled(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
              double factor);

// By the element type of a buffer pointer, and of a `restrict` pointer.

int stored(const int *_Nonnull COUNTED_BY(n) p, int n);
int stored(const long long *_Nonnull COUNTED_BY(n) p, int n);
void refill(int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p, int n);
void refill(long long *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p, int n);

// Implemented under other Swift names.

int count(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int count(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// One overload implemented safely, one the ordinary way, one not at all.

int partial(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int partial(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int partial(const double *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// A function template among the overloads.

template <class T> T generic(T x) { return x; }
int generic(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int generic(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// Called from C++ to run Swift callers of the safe functions.

int totalFromSwift(int count);

// Not selected, as no overload has these parameters.

int unmatched(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int unmatched(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int plainOverloads(const int *_Nonnull p, int n);
int plainOverloads(const long long *_Nonnull p, int n);

// Selected, then compared with the safe-interop signature.

// expected-note@+1{{'mismatched' can be implemented in Swift as '@cxx @implementation func mismatched(_ p: Span<Cell<CInt>>) -> CInt'}}
int mismatched(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
int mismatched(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
int mismatched(const double *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// expected-note@+1{{'p' declared here}}
void wrongSpecifier(int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p, int n);
void wrongSpecifier(long long *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p,
                    int n);

// Two overloads with the same safe-interop signature. Their counts differ.

// expected-note@+1{{found this candidate}}
int sameSignature(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{found this candidate}}
int sameSignature(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, long long n);
int sameSignature(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// Implemented twice.

int twice(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int twice(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int twice(const float *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int twice(const double *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// Overloads by a C++ reference, which is not supported yet.

struct Widget {
  int value;
};
// expected-note@+2{{'w' declared as a C++ reference here}}
int byReference(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                Widget &w);
// expected-note@+2{{'w' declared as a C++ reference here}}
int byReference(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                const Widget &w);

// An overload that is defined.

inline int alreadyDefined(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                          int n) {
  return n;
}
int alreadyDefined(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

#endif
