#ifndef TEST_INTEROP_CXX_SAFE_FF_IMPL_METHODS_H
#define TEST_INTEROP_CXX_SAFE_FF_IMPL_METHODS_H

#define COUNTED_BY(n) __attribute__((__counted_by__(n)))
#define NOESCAPE __attribute__((noescape))

struct Widget {
  int value;
};

struct Stats {
  int bias;

  static int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  static void fill(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n, int value);

  // A pointer that may escape.

  static int stored(const int *_Nonnull COUNTED_BY(n) p, int n);

  // Implemented under another Swift name.

  static int weighted(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                      int weight);

  // Overloads, one of them without a safe signature.

  static int total(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  static long long total(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p,
                         int n);
  static int total(int x);

  // Takes an object of its class.

  static int biased(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                    Stats stats);

  struct Nested {
    static int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  };

  // Called from C++ to run Swift callers of the safe functions.

  static int sumFromSwift(int count);

  // Instance methods, which are not supported yet.

  int sumMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int fillMethod(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int sumCellMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // A static and an instance overload.

  static int mixed(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int mixed(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // Implemented by a method that is not static, and the reverse.

  static int notStatic(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int notInstance(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // Compared with the safe-interop signature.

  // expected-note@+1{{'mismatched' can be implemented in Swift as '@cxx @implementation static func mismatched(_ p: Span<Cell<CInt>>) -> CInt'}}
  static int mismatched(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  // expected-note@+1{{no safe-interop signature can be derived from the declaration of 'plain'}}
  static int plain(const int *_Nonnull p, int n);

  // A C++ reference, which is not supported yet.

  // expected-note@+2{{'widget' declared as a C++ reference here}}
  static int byReference(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                         Widget &widget);

  // Implemented twice.

  static int twice(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};

// A class that is not trivially copyable.

class Tracked {
public:
  Tracked(const Tracked &);
  ~Tracked();

  static int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

private:
  static int hidden(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};

// A class in a namespace.

namespace Geometry {

struct Shape {
  static int area(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};

} // namespace Geometry

// A foreign reference type.

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:immortal")))
__attribute__((swift_attr("release:immortal"))) Node {
  static int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int sumMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};

// A static method of a base class is not a member of the derived class.

struct Base {
  static int inherited(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};
struct Derived : Base {
  static int own(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};

// A specialization of a class template.

template <class T> struct Box {
  // expected-note@+1{{no safe-interop signature can be derived from the declaration of 'sum'}}
  static int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};
using IntBox = Box<int>;

#endif
