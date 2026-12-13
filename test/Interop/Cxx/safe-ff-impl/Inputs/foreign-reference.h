#ifndef TEST_INTEROP_CXX_SAFE_FF_IMPL_FOREIGN_REFERENCE_H
#define TEST_INTEROP_CXX_SAFE_FF_IMPL_FOREIGN_REFERENCE_H

#define COUNTED_BY(n) __attribute__((__counted_by__(n)))
#define NOESCAPE __attribute__((noescape))

struct Widget {
  int value;
};

// A reference-counted foreign reference type. It is a class in Swift, so a
// method that is not const is implemented by a method that is not `mutating`
// too.

struct Counter;
void retainCounter(Counter *_Nonnull);
void releaseCounter(Counter *_Nonnull);

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:retainCounter")))
__attribute__((swift_attr("release:releaseCounter"))) Counter {
  int value;

  int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  void add(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  void fill(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // A pointer that may escape.

  int stored(const int *_Nonnull COUNTED_BY(n) p, int n) const;

  // Implemented under another Swift name.

  int weighted(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
               int weight) const;

  // Overloads.

  int total(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  long long total(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p,
                  int n) const;

  // Objects of the class next to a span.

  int join(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
           Counter *_Nonnull other) const;
  int joinNullable(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                   Counter *_Nullable other) const;
  int joinReference(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                    const Counter &other) const;

  // A reference to an object of a value type.

  int scaled(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
             const Widget &widget) const;
  // expected-note@+2{{'widget' declared as a C++ reference here}}
  int scaledSafely(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n,
                   const Widget &widget) const;

  // Results. Only a result returned retained (+1) can be implemented in Swift.

  Counter *_Nonnull retained(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                             int n) __attribute__((swift_attr("returns_retained")));
  Counter *_Nullable nullableRetained(
      const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n)
      __attribute__((swift_attr("returns_retained")));
  static Counter *_Nonnull larger(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                                  int n, Counter *_Nonnull first,
                                  Counter *_Nonnull second)
      __attribute__((swift_attr("returns_retained")));
  Counter *_Nonnull unretained(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                               int n)
      __attribute__((swift_attr("returns_unretained")));
  Counter *_Nonnull unannotated(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                                int n);

  // A const and a non-const overload have the same safe signature, and a
  // class has no `mutating` to tell them apart.

  // expected-note@+1{{found this candidate}}
  int adjust(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  // expected-note@+1{{found this candidate}}
  int adjust(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};

// An immortal foreign reference type is never retained or released.

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:immortal")))
__attribute__((swift_attr("release:immortal"))) Singleton {
  int value;

  int sum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  Singleton *_Nonnull itself(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                             int n) const;
};

// Virtual methods, which are not supported yet, and a method that is not
// virtual.

struct Polymorphic;
void retainPolymorphic(Polymorphic *_Nonnull);
void releasePolymorphic(Polymorphic *_Nonnull);

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:retainPolymorphic")))
__attribute__((swift_attr("release:releasePolymorphic"))) Polymorphic {
  virtual int virtualSum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                         int n) const;
  // expected-note@+1{{'pureSum' declared pure virtual here}}
  virtual int pureSum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                      int n) const = 0;
  int plainSum(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
};

// A class derived from a foreign reference type, and not annotated itself, is
// a subclass in Swift.

struct Base;
void retainBase(Base *_Nonnull);
void releaseBase(Base *_Nonnull);

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:retainBase")))
__attribute__((swift_attr("release:releaseBase"))) Base {
  int value;

  int inherited(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int baseOnly(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int hidden(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int hiddenToo(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  static int shared(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};

struct Derived : Base {
  int own(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int notAnOverride(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // Hide the methods of the base class.

  int hidden(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  int hiddenToo(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  static int shared(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
};

#endif // !TEST_INTEROP_CXX_SAFE_FF_IMPL_FOREIGN_REFERENCE_H
