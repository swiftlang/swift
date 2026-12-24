#ifndef TEST_INTEROP_CXX_SAFE_FF_IMPL_FUNCTIONS_H
#define TEST_INTEROP_CXX_SAFE_FF_IMPL_FUNCTIONS_H

#define COUNTED_BY(n) __attribute__((__counted_by__(n)))
#define COUNTED_BY_OR_NULL(n) __attribute__((__counted_by_or_null__(n)))
#define SIZED_BY(n) __attribute__((__sized_by__(n)))
#define ENDED_BY(end) __attribute__((__ended_by__(end)))
#define NULL_TERMINATED __attribute__((__terminated_by__(0)))
#define SINGLE __attribute__((__single__))
#define NOESCAPE __attribute__((noescape))
#define LIFETIMEBOUND __attribute__((lifetimebound))

// A counted pointer that does not escape is a span of cells.

int sumSpan(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
void fillSpan(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, int value);

// A `restrict` pointer that does not escape is a plain span.

int sumRestrict(const int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p,
                int n);
void fillRestrict(int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p, int n,
                  int value);
int sumRestrictBytes(const void *_Nonnull __restrict__ SIZED_BY(n) NOESCAPE p,
                     int n);
void fillRestrictBytes(void *_Nonnull __restrict__ SIZED_BY(n) NOESCAPE p,
                       int n, int value);

// A counted pointer that may escape is a buffer pointer.

const int *_Nullable findAny(const int *_Nonnull COUNTED_BY(n) p, int n,
                             const int *_Nonnull COUNTED_BY(m) NOESCAPE values,
                             int m);
int &elementAfter(int *_Nonnull COUNTED_BY(n) p, int n,
                  const int *_Nonnull COUNTED_BY(m) NOESCAPE prefix, int m);
int sumEscapingShared(const int *_Nonnull COUNTED_BY(n) p,
                      const int *_Nonnull COUNTED_BY(n) NOESCAPE q, int n);
int sumEscapingBytes(const void *_Nonnull SIZED_BY(n) p, int n,
                     const int *_Nonnull COUNTED_BY(m) NOESCAPE q, int m);
int sumBuffer(const int *_Nonnull COUNTED_BY(n) p, int n);
int sumRawBuffer(const void *_Nonnull SIZED_BY(n) p, int n);

// Only a nullable `_or_null` pointer is an optional.

int sumNullable(const int *_Nullable COUNTED_BY(n) NOESCAPE p, int n);
int sumUnspecified(const int *COUNTED_BY(n) NOESCAPE p, int n);
int sumOrNull(const int *_Nullable COUNTED_BY_OR_NULL(n) NOESCAPE p, int n);
int sumOrNullUnspecified(const int *COUNTED_BY_OR_NULL(n) NOESCAPE p, int n);
void fillOrNull(int *_Nullable COUNTED_BY_OR_NULL(n) NOESCAPE p, int n,
                int value);

// A parameter that is exactly a count is dropped.

int sumShared(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
              const int *_Nonnull COUNTED_BY(n) NOESCAPE q, int n);
int sumScaled(const int *_Nonnull COUNTED_BY(n * scale) NOESCAPE p, int n,
              int scale);
int sumFour(const int *_Nonnull COUNTED_BY(4) NOESCAPE p);
int sumCast(const int *_Nonnull COUNTED_BY((int)n) NOESCAPE p, int n);
int sumCountFirst(int n, const int *_Nonnull COUNTED_BY(n) NOESCAPE p);
int sumLongCount(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, long long n);

// The Swift name is free.

int sumRenamed(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int sumLabeled(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, int scale);

// Other parameters and the result are those of any implementation.

struct Pair {
  int first;
  int second;
};
struct Tracked {
  int value;
  Tracked(int value);
  Tracked(const Tracked &other);
  ~Tracked();
};
struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:retainSafeNode")))
__attribute__((swift_attr("release:releaseSafeNode"))) SafeNode {
  int refs = 1;
  int value = 0;
};
void retainSafeNode(SafeNode *_Nonnull node);
void releaseSafeNode(SafeNode *_Nonnull node);
int sumWithPair(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, Pair pair);
int sumWithTracked(Tracked tracked, const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                   int n);
int sumWithNode(SafeNode *_Nonnull node,
                const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
extern "C" int sumExternC(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int sumWithSingle(int *_Nonnull SINGLE first,
                  const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int endedByAndSpan(const int *_Nonnull ENDED_BY(end) start,
                   const int *_Nonnull end,
                   const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int terminatedAndSpan(const char *_Nonnull NULL_TERMINATED name,
                      const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
const int *_Nonnull firstOrSpan(const int *_Nonnull first LIFETIMEBOUND,
                                const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                                int n);

// Swift callers of a safe implementation, in its module and in another one.

int sumFromSwift(int count);
int sumFromClient(int count);

// Access levels

int sumInternal(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int sumPrivate(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// An implementation may be `@unsafe`.

int sumUnsafe(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// C++ callers may pass the same memory twice.

int fillThenSum(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                const int *_Nonnull COUNTED_BY(m) NOESCAPE q, int m);

// The signature must be the one derived from the declaration.

// expected-note@+1{{'mismatchCountKept' can be implemented in Swift as '@cxx @implementation func mismatchCountKept(_ p: Span<Cell<CInt>>) -> CInt'}}
int mismatchCountKept(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'mismatchCountDropped' can be implemented in Swift as '@cxx @implementation func mismatchCountDropped(_ p: Span<Cell<CInt>>, _ n: CInt, _ scale: CInt) -> CInt'}}
int mismatchCountDropped(const int *_Nonnull COUNTED_BY(n * scale) NOESCAPE p,
                         int n, int scale);
// expected-note@+1{{'mismatchBuffer' can be implemented in Swift as '@cxx @implementation func mismatchBuffer(_ p: UnsafeBufferPointer<CInt>, _ q: Span<Cell<CInt>>) -> CInt'}}
int mismatchBuffer(const int *_Nonnull COUNTED_BY(n) p, int n,
                   const int *_Nonnull COUNTED_BY(m) NOESCAPE q, int m);
// expected-note@+1{{'p' declared here}}
int mismatchKind(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
int mismatchElement(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
void mismatchMutability(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
int mismatchConstness(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
int mismatchSpan(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
void mismatchMutableSpan(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
int mismatchEscaping(const int *_Nonnull COUNTED_BY(n) p, int n);
// expected-note@+1{{'p' declared here}}
int mismatchRestrict(const int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p,
                     int n);
// expected-note@+2{{'p' declared here}}
void mismatchRestrictOwnership(
    int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
int mismatchInout(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
int mismatchBorrowing(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
int mismatchOptional(const int *_Nullable COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{'p' declared here}}
int mismatchNotOptional(const int *_Nullable COUNTED_BY_OR_NULL(n) NOESCAPE p,
                        int n);
// expected-note@+2{{'flag' declared here}}
int mismatchOther(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                  bool flag);
// expected-note@+2{{'value' declared here}}
int mismatchOtherInout(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                       int value);
// expected-note@+1{{'mismatchResult' can be implemented in Swift as '@cxx @implementation func mismatchResult(_ p: Span<Cell<CInt>>) -> CInt'}}
int mismatchResult(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
// expected-note@+3{{'p' declared here}}
// expected-note@+3{{'q' declared here}}
// expected-note@+1{{'mismatchSeveral' can be implemented in Swift as '@cxx @implementation func mismatchSeveral(_ p: Span<Cell<CInt>>, _ q: Span<MutableCell<CInt>>)'}}
void mismatchSeveral(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                     int *_Nonnull COUNTED_BY(m) NOESCAPE q, int m);

// A safe-interop result is not supported.

const int *_Nonnull COUNTED_BY(n) resultCounted(
    const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// Declarations without a safe-interop signature.

// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'plainPointer'}}
int plainPointer(const int *_Nonnull p, int n);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'sizedInts'}}
int sizedInts(const int *_Nonnull SIZED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'unsupportedCount'}}
int unsupportedCount(const int *_Nonnull COUNTED_BY(!n) NOESCAPE p, int n);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'sumBytes'}}
int sumBytes(const void *_Nonnull SIZED_BY(n) NOESCAPE p, int n);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'fillBytes'}}
void fillBytes(void *_Nonnull SIZED_BY(n) NOESCAPE p, int n, int value);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'sumBytesAndSpan'}}
int sumBytesAndSpan(const void *_Nonnull SIZED_BY(n) NOESCAPE p, int n,
                    const int *_Nonnull COUNTED_BY(m) NOESCAPE q, int m);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'sumIndirectAndSpan'}}
int sumIndirectAndSpan(const int *_Nonnull COUNTED_BY(*n) NOESCAPE p,
                       int *_Nonnull n,
                       const int *_Nonnull COUNTED_BY(m) NOESCAPE q, int m);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'sumEscapingIndirect'}}
int sumEscapingIndirect(const int *_Nonnull COUNTED_BY(*n) p, int *_Nonnull n,
                        const int *_Nonnull COUNTED_BY(m) NOESCAPE q, int m);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'sizedIntsAndSpan'}}
int sizedIntsAndSpan(const int *_Nonnull SIZED_BY(n) NOESCAPE p, int n,
                     const int *_Nonnull COUNTED_BY(m) NOESCAPE q, int m);
struct Incomplete;
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'incompleteAndSpan'}}
int incompleteAndSpan(const Incomplete *_Nonnull COUNTED_BY(n) NOESCAPE p,
                      int n, const int *_Nonnull COUNTED_BY(m) NOESCAPE q,
                      int m);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'resultPointer'}}
const int *_Nonnull COUNTED_BY(n) resultPointer(
    const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
struct __attribute__((swift_attr("~Escapable"))) View {
  const int *_Nullable p;
};
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'viewOf'}}
View viewOf(const int *_Nonnull src LIFETIMEBOUND,
            const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// A parameter the generated entry point cannot name.

int unnamedParameter(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, int);

// Members and reference parameters are not supported yet.

namespace SafeNS {
int sumInNamespace(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
}
struct SafeRecord {
  int value;
  static int sumStatic(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int sumMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int sumCellMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
};
// expected-note@+2{{'value' declared as a C++ reference here}}
void fillFromReference(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                       const int &value);
// expected-note@+2{{'counter' declared as a C++ reference here}}
int countInto(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
              int &counter);
int sumRValue(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, int &&x);

// The rules of any `@cxx` implementation.

inline int sumDefined(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) {
  return n;
}
inline int sumInline(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
inline int sumInlineMismatched(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                               int n);
int sumWithTrackedBorrowing(Tracked tracked,
                            const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int sumWithTrackedConsuming(Tracked tracked,
                            const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
SafeNode *_Nonnull nodeUnretained(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                                  int n);
extern "C" int swift_retain_n(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                              int n);
int sumUnavailable(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n)
    __attribute__((availability(swift, unavailable)));

// Overloads are not selected yet.

int sumOverloaded(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
long long sumOverloaded(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p,
                        int n);

// Effects

int sumAsync(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
int sumThrowing(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

#endif
