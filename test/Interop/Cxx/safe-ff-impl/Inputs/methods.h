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

  // Instance methods that are const and not const, and one implemented
  // under another Swift name.

  int sumMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  void fillMethod(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int weightedMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                     int weight) const;

  // A pointer that may escape, and a `restrict` pointer.

  int storedMethod(const int *_Nonnull COUNTED_BY(n) p, int n) const;
  void refillMethod(int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p,
                    int n);

  // A const and a non-const overload.

  int both(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int both(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

  // Overloaded instance methods.

  int count(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int count(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // Implemented in an extension of a `Ref` of a cell, which is not supported
  // yet.

  int sumCellMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // A static and an instance overload.

  static int mixed(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int mixed(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // Called from C++ to run Swift callers of the safe methods.

  int sumMethodFromSwift(int count) const;

  // Implemented by a method that is not static, and the reverse.

  static int notStatic(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int notInstance(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // Implemented without `@unsafe`.

  int unmarkedConst(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int unmarkedNonConst(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

  // Implemented by a method whose `mutating` does not agree with `const`.

  int constMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int nonConstMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

  // Implemented by a method that borrows or consumes `self`.

  int borrowed(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int consumed(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // Compared with the safe-interop signature.

  // expected-note@+1{{'mismatched' can be implemented in Swift as '@cxx @implementation static func mismatched(_ p: Span<Cell<CInt>>) -> CInt'}}
  static int mismatched(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  // expected-note@+1{{'mismatchedMutating' can be implemented in Swift as '@cxx @implementation mutating func mismatchedMutating(_ p: Span<MutableCell<CInt>>)'}}
  void mismatchedMutating(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  // expected-note@+2{{'p' declared here}}
  int mismatchedRestrict(
      const int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p, int n) const;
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
  explicit Tracked(int value);
  Tracked(const Tracked &);
  ~Tracked();

  static int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

  int sumMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  void fillMethod(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

  int value;
  static int copies;

private:
  static int hidden(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int hiddenMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
};

// A class in a namespace.

namespace Geometry {

struct Shape {
  int sides;

  static int area(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  int perimeter(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
};

} // namespace Geometry

// Virtual methods, which are not supported yet, and a method that is not
// virtual.

struct Sensor {
  int offset;

  virtual int read(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int average(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
};

struct Thermometer : Sensor {
  int read(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const override;
};

// A pure virtual method cannot be implemented.

struct Abstract {
  // expected-note@+1{{'pureMethod' declared pure virtual here}}
  virtual int pureMethod(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                         int n) const = 0;
};

// A foreign reference type, whose instance methods are not supported yet.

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
