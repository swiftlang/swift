// RUN: rm -rf %t
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify %t%{fs-sep}test.swift \
// RUN:   -I %t%{fs-sep}Inputs \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -disable-availability-checking \
// RUN:   -strict-memory-safety \
// RUN:   -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}proj.h

// Using an unsafe C++ projection should say why it is unsafe, at the C++
// declaration responsible.

//--- Inputs/module.modulemap
module Proj {
    header "proj.h"
    requires cplusplus
}

//--- Inputs/proj.h
#include "swift/bridging"

// The user-declared copy constructor makes Owner self-contained, so returning
// a pointer out of it is a projection.
// expected-note@+1 2 {{this type has unknown escapability: its member 'ptr' is a pointer or reference, and Swift cannot tell whether it owns what it points to}}
struct Owner {
  void *ptr;
  Owner(const Owner &);

  // expected-note@+1 2 {{this returns a pointer or reference into a type that owns its storage}}
  int *data() const;
};

// A method returning an iterator does not keep the storage it points into
// alive, whoever owns it.
struct Iter {
  using iterator_category = int;
  int operator*() const;
};
struct HasIter {
  int x;
  // expected-note@+1 {{this returns an iterator, which does not keep the underlying storage alive}}
  Iter get() const;
};

// A non-escapable view projected out of a self-contained type is not a
// projection Swift cannot check: its lifetime annotation says it borrows
// 'self', and Swift enforces that.
struct SWIFT_NONESCAPABLE Slice {
  const int *p;
};
// expected-note@+1 {{this type has unknown escapability: its member 'ptr' is a pointer or reference, and Swift cannot tell whether it owns what it points to}}
struct SelfContained {
  void *ptr;
  SelfContained(const SelfContained &);

  Slice slice() const [[clang::lifetimebound]];
};

// A handful of standard library methods are known to be hard to use correctly.
// Declared here rather than included, since a note in a real system header is
// suppressed -- see no-reason-in-system-header.swift.
namespace std {
template <class T>
struct set {
  T x;
  // expected-note@+1 {{this standard library method is known to be hard to use correctly from Swift}}
  void insert(T value);
};
} // namespace std
using IntSet = std::set<int>;

// A member inherited into a derived type is imported as a clone of the base's,
// and is explained by the rule applied to the original.
// expected-note@+1 {{this type has unknown escapability: it depends on 'Owner', whose escapability is unknown}}
struct Derived : Owner {};

//--- test.swift
import Proj

func use(_ o: Owner) {
  _ = unsafe o.__dataUnsafe()
  _ = o.__dataUnsafe() // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method '__dataUnsafe()'}}
  // expected-note@-2 {{reference to parameter 'o' involves unsafe type 'Owner'}}
}

func useIterator(_ h: HasIter) {
  _ = h.__getUnsafe() // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method '__getUnsafe()'}}
}

func useView(_ s: SelfContained) {
  // Only the owner's type is unsafe; the accessor itself is not.
  _ = s.__sliceUnsafe() // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to parameter 's' involves unsafe type 'SelfContained'}}
  // expected-note@-2 {{argument 'self' in call to instance method '__sliceUnsafe' has unsafe type 'SelfContained'}}
  _ = unsafe s.slice()
}

func useStdMethod(_ s: IntSet) {
  var set = s
  set.__insertUnsafe(1) // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method '__insertUnsafe'}}
}

// The note lands on the base's method, which is the one the rule was applied to.
func useClonedMember(_ d: Derived) {
  _ = d.__dataUnsafe() // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method '__dataUnsafe()'}}
  // expected-note@-2 {{reference to parameter 'd' involves unsafe type 'Derived'}}
}
