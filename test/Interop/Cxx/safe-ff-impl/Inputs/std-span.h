#ifndef TEST_INTEROP_CXX_SAFE_FF_IMPL_STD_SPAN_H
#define TEST_INTEROP_CXX_SAFE_FF_IMPL_STD_SPAN_H

#include <span>

#define COUNTED_BY(n) __attribute__((__counted_by__(n)))
#define NOESCAPE __attribute__((noescape))

using ConstSpanOfInt = std::span<const int>;
using SpanOfInt = std::span<int>;

struct Pair {
  int first;
  int second;
};

template <class T> struct Box {
  T value;
};

// A span that does not escape.

int sumSpan(ConstSpanOfInt s NOESCAPE);
void fillSpan(SpanOfInt s NOESCAPE, int value);

// Implemented under another Swift name.

int countSpan(ConstSpanOfInt s NOESCAPE);

// Two spans, a span next to a counted pointer, and next to a reference.

void copySpan(SpanOfInt destination NOESCAPE, ConstSpanOfInt source NOESCAPE);
int dotProduct(ConstSpanOfInt a NOESCAPE,
               const int *_Nonnull COUNTED_BY(n) NOESCAPE b, int n);
void sumInto(ConstSpanOfInt s NOESCAPE, int &result);

// A span next to a pointer that may escape, and next to a `restrict` pointer.

int sumStored(ConstSpanOfInt s NOESCAPE, const int *_Nonnull COUNTED_BY(n) p,
              int n);
void copyRestrict(ConstSpanOfInt s NOESCAPE,
                  int *_Nonnull __restrict__ COUNTED_BY(n) NOESCAPE p, int n);

// A span that may escape, next to one that does not.

int sumKept(ConstSpanOfInt kept, ConstSpanOfInt s NOESCAPE);

// Elements that are a class, a class template behind a type alias, a pointer.

using SpanOfPair = std::span<Pair>;
using IntBox = Box<int>;
using ConstSpanOfIntBox = std::span<const IntBox>;
using ConstSpanOfPointer = std::span<const int *const>;

void swapPairs(SpanOfPair s NOESCAPE);
int sumBoxes(ConstSpanOfIntBox s NOESCAPE);
int countNonNull(ConstSpanOfPointer s NOESCAPE);

// A fixed extent.

using ConstSpanOfFourInts = std::span<const int, 4>;
using SpanOfFourInts = std::span<int, 4>;

int sumFour(ConstSpanOfFourInts s NOESCAPE);
void fillFour(SpanOfFourInts s NOESCAPE);

// A type alias in a namespace, and one of an alias template.

namespace Maths {
using Ints = std::span<const int>;
int sum(Ints s NOESCAPE);
} // namespace Maths

template <class T> using View = std::span<const T>;
using IntView = View<int>;

int sumView(IntView s NOESCAPE);

// Overloads.

int pick(ConstSpanOfInt s NOESCAPE);
int pick(SpanOfInt s NOESCAPE);

// Methods of a value type.

struct Accumulator {
  int total;

  static int count(ConstSpanOfInt s NOESCAPE);
  int sum(ConstSpanOfInt s NOESCAPE) const;
  void add(ConstSpanOfInt s NOESCAPE);

  // Implemented in extensions of a `Ref` of a cell.

  int peak(ConstSpanOfInt s NOESCAPE) const;
  void clear(SpanOfInt s NOESCAPE);
};

// Methods of a foreign reference type, one of them virtual.

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:immortal")))
__attribute__((swift_attr("release:immortal"))) Shape {
  int sides = 0;

  virtual int area(ConstSpanOfInt s NOESCAPE) const;
  int scaled(ConstSpanOfInt s NOESCAPE) const;
};

struct Square : Shape {
  int area(ConstSpanOfInt s NOESCAPE) const override;
};

struct Circle : Shape {
  int area(ConstSpanOfInt s NOESCAPE) const override;
};

// Elements that are pointers to objects of a foreign reference type.

using SpanOfShapePointer = std::span<Shape *>;
using ConstSpanOfNonnullShape = std::span<Shape *_Nonnull const>;

void clearShapes(SpanOfShapePointer s NOESCAPE);
int sumSides(ConstSpanOfNonnullShape s NOESCAPE);

// Swift callers of safe functions and of the virtual method, which is
// dispatched.

int spansFromSwift(int count);
int callArea(Shape *_Nonnull shape, ConstSpanOfInt s);

// Mismatches.

// expected-note@+1{{'s' declared here}}
int mismatchSpan(ConstSpanOfInt s NOESCAPE);
// expected-note@+1{{'s' declared here}}
void mismatchMutableSpan(SpanOfInt s NOESCAPE);
// expected-note@+1{{'s' declared here}}
int mismatchConstness(ConstSpanOfInt s NOESCAPE);
// expected-note@+1{{'s' declared here}}
void mismatchMutability(SpanOfInt s NOESCAPE);
// expected-note@+1{{'s' declared here}}
int mismatchElement(ConstSpanOfInt s NOESCAPE);
// expected-note@+1{{'s' declared here}}
int mismatchOptional(ConstSpanOfInt s NOESCAPE);
// expected-note@+1{{'s' declared here}}
int mismatchPointer(ConstSpanOfPointer s NOESCAPE);
// expected-note@+1{{'kept' declared here}}
int mismatchKept(ConstSpanOfInt kept, ConstSpanOfInt s NOESCAPE);

// A reference next to the span.

// expected-note@+1{{'result' declared as a C++ reference here}}
void missingUnsafe(ConstSpanOfInt s NOESCAPE, int &result);

// Two overloads with the same safe signature.

// expected-note@+1{{found this candidate}}
int sameSignature(ConstSpanOfInt s NOESCAPE);
// expected-note@+1{{found this candidate}}
int sameSignature(const int *_Nonnull COUNTED_BY(n) NOESCAPE p, int n);

// No safe signature.

using ConstSpanOfBox = std::span<const Box<int>>;

// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'escapingSpan'}}
int escapingSpan(ConstSpanOfInt s);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'spanReference'}}
int spanReference(const ConstSpanOfInt &s);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'unaliasedSpan'}}
int unaliasedSpan(std::span<const int> s NOESCAPE);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'aliasTemplateSpan'}}
int aliasTemplateSpan(View<int> s NOESCAPE);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'unaliasedElement'}}
int unaliasedElement(ConstSpanOfBox s NOESCAPE);

using SpanOfShape = std::span<Shape>;
using ConstSpanOfShape = std::span<const Shape>;

// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'objectElements'}}
int objectElements(SpanOfShape s NOESCAPE);
// expected-note@+1{{no safe-interop signature can be derived from the declaration of 'constObjectElements'}}
int constObjectElements(ConstSpanOfShape s NOESCAPE);

#endif // TEST_INTEROP_CXX_SAFE_FF_IMPL_STD_SPAN_H
