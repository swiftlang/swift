#ifndef TEST_INTEROP_CXX_SAFE_FF_IMPL_VIRTUAL_H
#define TEST_INTEROP_CXX_SAFE_FF_IMPL_VIRTUAL_H

#define COUNTED_BY(n) __attribute__((__counted_by__(n)))
#define NOESCAPE __attribute__((noescape))

// A foreign reference type with virtual methods. Swift code calls them
// through the object's vtable.

struct Shape;
void retainShape(Shape *_Nonnull);
void releaseShape(Shape *_Nonnull);

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:retainShape")))
__attribute__((swift_attr("release:releaseShape"))) Shape {
  int sides;

  // The key function.
  // expected-note@+1{{overridden declaration is here}}
  virtual int area(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // Implemented under another Swift name.
  virtual void fill(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

  // Defined in C++.
  virtual int native(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;

  // Overloads.
  virtual int total(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  virtual long long total(const long long *_Nonnull COUNTED_BY(n) NOESCAPE p,
                          int n) const;

  // Not virtual.
  int plain(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
};

// A class derived from a foreign reference type, and not annotated itself, is
// a subclass in Swift. This one's overrides are defined in C++.

struct Circle : Shape {
  int area(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const override;
  void fill(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) override;
};

// This one's are defined in Swift.

struct Square : Shape {
  // The key function.
  int area(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const override;
  void fill(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) override;
  int native(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const override;

  // A virtual method of its own.
  virtual int corners(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
};

// A class whose implementations are rejected.

struct Triangle : Shape {
  int area(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const override;
  // expected-note@+1{{'p' declared here}}
  int native(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const override;
  virtual int corners(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  virtual int height(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  virtual int base(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
};

// The override of a method of a base class that is not the primary one is
// reached through a thunk that adjusts `this`. It is not an override in Swift.

struct Second {
  int second;

  // The key function, in C++.
  virtual int fromSecond(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                         int n) const;
};

struct Multi : Shape, Second {
  int fromSecond(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                 int n) const override;
};

// A pure virtual method cannot be implemented. Its override can.

struct Abstract;
void retainAbstract(Abstract *_Nonnull);
void releaseAbstract(Abstract *_Nonnull);

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:retainAbstract")))
__attribute__((swift_attr("release:releaseAbstract"))) Abstract {
  // The key function, in C++.
  virtual int anchor() const;
  // expected-note@+1{{'pure' declared pure virtual here}}
  virtual int pure(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                   int n) const = 0;
};

struct Concrete : Abstract {
  int pure(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const override;
};

// Swift callers of `Shape::area`, implemented in Swift. C++ chooses the class
// of the object.

int callArea(Shape *_Nonnull shape, const int *_Nonnull p, int n);

// A value type with virtual methods.

struct Animal {
  int legs;

  // The key function.
  virtual int sound(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const;
  virtual void feed(int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);
  virtual int unmarked(const int *_Nonnull COUNTED_BY(n) NOESCAPE p,
                       int n) const;
};

struct Dog : Animal {
  int sound(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n) const override;
};

// A virtual method with a `restrict` pointer.

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:immortal")))
__attribute__((swift_attr("release:immortal"))) Painter {
  int color;

  // The key function.
  virtual void paint(int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p,
                     int n);
};

#endif // !TEST_INTEROP_CXX_SAFE_FF_IMPL_VIRTUAL_H
