// Checking an expression for unusable foreign types must not request the
// interface type of a stored property whose type is still being inferred.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -suppress-notes \
// RUN:     -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default \
// RUN:     %t%{fs-sep}main.swift

//--- Inputs/module.modulemap
module ProtectedDtor {
  header "protected-dtor.h"
  requires cplusplus
}

//--- Inputs/protected-dtor.h
#pragma once

class ProtectedDtorBase {
public:
  ProtectedDtorBase() = default;
  ProtectedDtorBase(const ProtectedDtorBase &) = default;
protected:
  ~ProtectedDtorBase() {}
};

struct InheritsProtectedDtorBase : ProtectedDtorBase {};

//--- main.swift
import ProtectedDtor

// Importing InheritsProtectedDtorBase also imports ProtectedDtorBase, which
// can only be used as a base class.
func takesDerived(_ d: InheritsProtectedDtorBase) {}

// Outer<T>.Inner has Outer<T> as its parent type, but holding an Inner does not
// hold an Outer, so the initializers below must not look at the stored
// properties of Outer, whose types are not known yet.
struct Outer<T> {
  struct Inner {}

  var inner = Inner()
  var dict = Dictionary<Int, Inner>()
}

// Initializers whose types hold the enclosing struct itself.
struct Tree {
  var kids = [Tree]()
}

struct NamesItsOwnMetatype {
  var x = 0
  var y = NamesItsOwnMetatype.makeY()
  static func makeY() -> Int { 0 }
}

// Such initializers are still diagnosed.
struct TreeWithBase {
  var kids = [TreeWithBase]() // expected-error {{contains C++ class 'ProtectedDtorBase'}}
  var base: ProtectedDtorBase? = nil // expected-error {{contains C++ class 'ProtectedDtorBase'}}
}
