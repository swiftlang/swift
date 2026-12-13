#ifndef TEST_INTEROP_CXX_SAFE_FF_IMPL_REFERENCES_H
#define TEST_INTEROP_CXX_SAFE_FF_IMPL_REFERENCES_H

#define COUNTED_BY(n) __attribute__((__counted_by__(n)))
#define NOESCAPE __attribute__((noescape))

struct Pair {
  int first;
  int second;
};

// A class that is not trivially copyable.

class Tracked {
public:
  explicit Tracked(int value);
  Tracked(const Tracked &);
  ~Tracked();

  int value;
  static int copies;
};

// A foreign reference type.

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:immortal")))
__attribute__((swift_attr("release:immortal"))) Node {
  int value;
};

// A const reference, and a reference that is not const.

void fillFrom(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, const int &value);
void countInto(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
               int &counter);

// A reference next to a pointer that may escape, and next to a `restrict`
// pointer.

void storeInto(int *_Nonnull COUNTED_BY(n) p, int n, int &counter);
void refillFrom(int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p, int n,
                const int &value);

// A class behind the reference.

int sumWith(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
            const Pair &pair);
void minMax(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, Pair &result);

// A class that is not trivially copyable.

int sumTracked(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
               const Tracked &tracked);
void storeTracked(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                  Tracked &tracked);

// A foreign reference type.

int sumNode(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
            const Node &node);
void storeNode(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
               Node &node);

// A pointer behind the reference.

int firstAfter(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
               const int *_Nonnull const &cursor);
void advance(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
             const int *_Nonnull &cursor);

// Two references, implemented under another Swift name.

void scaleInto(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
               const int &factor, int &result);

// A member of a namespace, a static method and instance methods.

namespace Maths {
void sumInto(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, int &result);
} // namespace Maths

struct Accumulator {
  int total;

  static void reset(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                    Accumulator &accumulator);
  int scaled(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
             const int &factor) const;
  void drain(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
             Accumulator &other);
};

// Called from C++ to run Swift callers of the safe functions.

int referencesFromSwift(int count);

// A const reference that is not `borrowing`.

void notBorrowing(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                  const int &value);
void constInOut(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                const int &value);

// A reference that is not `inout`.

// expected-note@+2{{'counter' declared here}}
void notInOut(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
              int &counter);
// expected-note@+2{{'counter' declared here}}
void borrowedInOut(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                   int &counter);
// expected-note@+2{{'node' declared here}}
void nodeInOut(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
               Node &node);

struct Checked {
  // expected-note@+2{{'counter' declared here}}
  int notInOut(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
               int &counter) const;
};

// expected-note@+1{{'keptCount' can be implemented in Swift as '@cxx @implementation func keptCount(_ p: Span<Cell<CInt>>, _ value: borrowing CInt, _ counter: inout CInt)'}}
void keptCount(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
               const int &value, int &counter);

// Implemented without `@unsafe`.

// expected-note@+2{{'value' declared as a C++ reference here}}
void unmarked(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
              const int &value,
              int &counter); // expected-note{{'counter' declared as a C++ reference here}}

// A count that is passed by reference.

// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'countByReference'}}
int countByReference(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                     const int &n);

// A reference to a type that is not escapable, which gives the function a
// lifetime dependence.

struct __attribute__((swift_attr("~Escapable"))) View {
  const int *_Nullable p;
};
void captureView(View &out, View source [[clang::lifetime_capture_by(out)]],
                 const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
void fillView(View &out, const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

#endif
