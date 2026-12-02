// Importing a 'lifetimebound' C array parameter whose dependent result is
// Escapable must not trip the C array projection verifier (in asserts builds).

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -typecheck %t/main.swift -I %t/include -cxx-interoperability-mode=default
// RUN: %target-swift-frontend -typecheck %t/main.swift -I %t/include -cxx-interoperability-mode=default -enable-experimental-feature ModernImportedCArrays -target %target-has-inline-array-triple -DMODERN_C_ARRAYS

// REQUIRES: swift_feature_ModernImportedCArrays

//--- include/module.modulemap
module LifetimeboundCArray {
  header "lifetimebound-c-array.h"
  requires cplusplus
}

//--- include/lifetimebound-c-array.h
#pragma once

// Escapable result: Swift drops the dependency when transforming the type.
struct View {
  View(const int (&arr [[clang::lifetimebound]])[2]);
  const int *p;
};

inline const int *first(const int (&arr [[clang::lifetimebound]])[2]) {
  return arr;
}

// Non-escapable result: the dependency survives type transformation.
struct __attribute__((swift_attr("~Escapable"))) NonEscapableView {
  NonEscapableView(const int (&arr [[clang::lifetimebound]])[2]);
  const int *p;
};

//--- main.swift
import LifetimeboundCArray

func takesView(_ v: View) {}
func takesNonEscapableView(_ v: borrowing NonEscapableView) {}

#if MODERN_C_ARRAYS
func callsFirst(_ arr: [2 of CInt]) {
  _ = first(arr)
}
#else
func callsFirst(_ arr: (CInt, CInt)) {
  _ = first(arr)
}
#endif
