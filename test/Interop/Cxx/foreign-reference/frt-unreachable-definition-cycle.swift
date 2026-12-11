// Inferring the type of a stored property type-checks its initializer. Checking
// for unusable foreign types must not request the type of that property again,
// so uses are checked once type-checking is done.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify %t%{fs-sep}main.swift \
// RUN:   -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -target %target-swift-5.8-abi-triple -parse-as-library -module-name main

// Uses in a file type-checked before any unusable type is imported are still
// checked once one is.
// RUN: %target-swift-frontend -typecheck -verify \
// RUN:   %t%{fs-sep}first.swift %t%{fs-sep}second.swift \
// RUN:   -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -target %target-swift-5.8-abi-triple -parse-as-library -module-name FileOrder

// Uses in function bodies that SILGen type-checks are still checked.
// RUN: %target-swift-frontend -emit-silgen -o /dev/null -verify \
// RUN:   %t%{fs-sep}lazy.swift -experimental-lazy-typecheck \
// RUN:   -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -target %target-swift-5.8-abi-triple -parse-as-library -module-name Lazy

//--- Inputs/module.modulemap
module Lib {
  explicit module Base { header "Base.h" export * }
  // Explicit and not imported by Swift, so Anchor's definition is unreachable.
  explicit module Hidden { header "Hidden.h" export * }
  explicit module Visible { header "Visible.h" export * }
}

//--- Inputs/Base.h
#pragma once

namespace NS {
template <typename T>
class __attribute__((swift_attr("import_reference")))
      __attribute__((swift_attr("retain:.ref")))
      __attribute__((swift_attr("release:.deref")))
      __attribute__((swift_attr("returned_as_unretained_by_default")))
      RefCountedBase {
public:
  void ref() const {}
  void deref() const {}
};
} // namespace NS

//--- Inputs/Hidden.h
#pragma once
#include "Base.h"

namespace NS {
class Anchor : public RefCountedBase<Anchor> {};
} // namespace NS

//--- Inputs/Visible.h
#pragma once
#include "Base.h"

namespace NS {
class Anchor; // Only forward-declared.

struct Handle {
  const Anchor *anchor;
};
struct Key {
  Handle handle;
};
Key makeKey();
} // namespace NS

//--- main.swift
import Lib.Visible

// Imports Anchor, which is unusable. This comes first, so that Anchor is
// imported before the declarations below are type-checked.
func takesKey(_ k: NS.Key) {} // expected-error {{type 'NS.Key' cannot be used because it contains foreign reference type 'Anchor', whose definition is not reachable}}

// MARK: Initializers whose types hold the enclosing struct

struct Tree {
  var kids = [Tree]()
}

struct NamesItsOwnMetatype {
  var x = 0
  var y = NamesItsOwnMetatype.makeY()
  static func makeY() -> Int { 0 }
}

struct LocalVariable {
  var x = { let v: LocalVariable? = nil; _ = v; return 0 }()
}

struct LocalFunction {
  var x = { func f(_: LocalFunction) {}; return 0 }()
}

// Outer<T>.Inner is nested in Outer<T>.
struct Outer<T> {
  struct Inner {}

  var inner = Inner()
  var dict = Dictionary<Int, Inner>()
}

// Such initializers are still diagnosed.
struct TreeWithKey {
  var kids = [TreeWithKey]() // expected-error {{contains foreign reference type 'Anchor'}}
  var key: NS.Key // expected-error {{contains foreign reference type 'Anchor'}}
}

// The initializer of a lazy property moves into its getter, along with the
// local declarations in it. They still share one error.
struct LazyWithLocalFunction {
  lazy var key = { func f(_ k: NS.Key) {}; return NS.makeKey() }() // expected-error {{contains foreign reference type 'Anchor'}}
}

// MARK: Nested types

// A value of a nested type does not hold a value of its parent type.
struct HoldsKey {
  var key: NS.Key // expected-error {{contains foreign reference type 'Anchor'}}
  struct Nested {}
  struct GenericNested<U> {}
  typealias GenericAlias<U> = Int
}
func takesNested(_ n: HoldsKey.Nested) {}
typealias UnboundGenericNested = HoldsKey.GenericNested
typealias UnboundGenericAlias = HoldsKey.GenericAlias

// But it may hold values of its parent type's generic arguments.
struct GenericOuter<T> {
  struct Inner {
    var t: T
  }
}
func takesInner(_ i: GenericOuter<NS.Key>.Inner) {} // expected-error {{contains foreign reference type 'Anchor'}}

//--- first.swift
// Type-checked first. Nothing unusable has been imported yet: Wrapper's stored
// properties are only resolved while type-checking second.swift.
func takesWrapper(_ w: Wrapper) {} // expected-error {{type 'Wrapper' cannot be used because it contains foreign reference type 'Anchor'}}

//--- second.swift
import Lib.Visible

struct Wrapper {
  var key: NS.Key // expected-error {{contains foreign reference type 'Anchor'}}
}

//--- lazy.swift
import Lib.Visible

// With -experimental-lazy-typecheck, SILGen type-checks this body.
public func makesKey() {
  _ = NS.makeKey() // expected-error {{contains foreign reference type 'Anchor'}}
}
