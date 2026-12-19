#ifndef TEST_INTEROP_CXX_CXX_IMPL_CELL_SELF_H
#define TEST_INTEROP_CXX_CXX_IMPL_CELL_SELF_H

// Methods whose `this` may alias their arguments or be reached from a
// callback

struct Counter {
  int count;

  // Adds `x` to `count` twice.
  void absorbTwice(const int &x);
  // Adds `count` to `x` twice.
  void addTwice(int &x) const;
  // Reads `count` before and after calling `f`: first * 100 + second.
  int readAroundCallback(void (*_Nonnull f)()) const;

  // A const and a non-const overload
  int which() const;
  int which();

  // Overloads by parameter type
  void bump(int by);
  void bump(double by);

  void renamedTarget();
  void absorb(const Counter &other);
};

// Swift calls a method through its imported declaration.
int callBump(Counter &counter, int by);

// Member operators

struct Vector {
  int x;

  Vector &operator+=(const Vector &rhs);
  bool operator==(const Vector &rhs) const;
};

// A struct too large to be returned in registers is returned indirectly

struct Triple {
  long long a;
  long long b;
  long long c;
};

struct Holder {
  int value;

  Triple spread(int k) const;
};

// Virtual methods

struct Shape {
  int sides;

  virtual int area() const;
  virtual void grow(int by);
};

// A class with a copy constructor and a destructor

class Tracked {
public:
  Tracked(int value);
  Tracked(const Tracked &other);
  ~Tracked();
  int value;

  void touch();
};

// A struct of a namespace

namespace geometry {
struct Point {
  int x;

  void moveBy(int dx);
};
} // namespace geometry

// Rejected implementations

struct Rejections {
  int value;

  static int make();
  void mutated();
  void constInMutableCell() const;
  void nonConstInCell();
  void twice();
  void both();
  void borrowed();
  void consumed();
  void inCell();
  void escapes();
  void captured();
};

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:immortal")))
__attribute__((swift_attr("release:immortal"))) Node {
  int value;

  void visit();
};

#endif // TEST_INTEROP_CXX_CXX_IMPL_CELL_SELF_H
