#ifndef TEST_INTEROP_CXX_SAFE_FF_IMPL_CELL_SELF_H
#define TEST_INTEROP_CXX_SAFE_FF_IMPL_CELL_SELF_H

#define COUNTED_BY(n) __attribute__((__counted_by__(n)))
#define NOESCAPE __attribute__((noescape))

struct Counter {
  int count;

  // Methods that are const and not const.

  int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  void fill(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

  // A const and a non-const overload.

  int which(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int which(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

  // Overloads, one of them without a safe signature.

  int measure(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int measure(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int measure(int x) const;

  // Implemented under another Swift name.

  int weighted(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
               int weight) const;

  // A pointer that may escape, and a `restrict` pointer.

  int stored(const int *_Nonnull COUNTED_BY(n) p, int n) const;
  void refill(int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p, int n);

  // A reference next to the pointer.

  void sumInto(int &result, const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
               int n) const;

  // One overload implemented in an extension of the struct.

  int mixed(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int mixed(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

  // Called from C++ to run Swift callers of the safe methods.

  int sumFromSwift(int count) const;
};

// A class that is not trivially copyable.

class Tracked {
public:
  explicit Tracked(int value);
  Tracked(const Tracked &);
  ~Tracked();

  int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  int value;
  static int copies;
};

// A class in a namespace.

namespace Geometry {

struct Point {
  int x;

  void moveBy(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};

} // namespace Geometry

// Virtual methods, and a method that is not virtual.

struct Shape {
  int sides;

  virtual int area(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  virtual void grow(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int plain(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
};

// Rejected implementations.

struct Rejections {
  int value;

  static int make(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int mutated(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int borrowed(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int consumed(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int constInMutableCell(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                         int n) const;
  int nonConstInCell(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int twice(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int both(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int inRef(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // expected-note@+1{{'result' declared as a C++ reference here}}
  void unmarked(int &result, const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                int n) const;

  // Compared with the safe-interop signature.

  // expected-note@+1{{'p' declared here}}
  int mismatched(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  // expected-note@+1{{'mismatchedCount' can be implemented in Swift as '@cxx @implementation func mismatchedCount(_ p: Span<MutableCell<CInt>>)'}}
  void mismatchedCount(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  // expected-note@+1{{'mismatchedResult' can be implemented in Swift as '@cxx @implementation func mismatchedResult(_ p: Span<Cell<CInt>>) -> CInt'}}
  int mismatchedResult(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};

// A foreign reference type.

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:immortal")))
__attribute__((swift_attr("release:immortal"))) Node {
  int visit(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
};

#endif
