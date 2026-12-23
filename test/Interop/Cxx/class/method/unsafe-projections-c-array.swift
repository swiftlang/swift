// Test C++ methods that are renamed as unsafe and also involve C arrays. Their
// '__<name>Unsafe' migration stubs are imported from the same C++ method, so
// they need the same C array projections as the method itself.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unrelated %t/typecheck.swift -I %t/include -cxx-interoperability-mode=default -Xcc -std=c++23 -enable-experimental-feature ImportInlineArrays -target %target-has-inline-array-triple
// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unrelated %t/typecheck.swift -I %t/include -cxx-interoperability-mode=default -Xcc -std=c++23

// REQUIRES: swift_feature_ImportInlineArrays

//--- include/module.modulemap
module CArrayMethods {
  header "c-array-methods.h"
  requires cplusplus
  export *
}

//--- include/c-array-methods.h
// The user-declared copy constructor makes `Owner` self-contained, so returning
// a pointer out of it is a projection, which is unsafe.
struct Owner {
  Owner(const Owner &);

  int (*mutableArray())[4];
  int (*constArray() const)[4];
};

//--- typecheck.swift
import CArrayMethods

func same<T>(_: T, _: T) {}

@available(anyAppleOS 26, *)
func test(_ owner: inout Owner, _ constOwner: Owner) {
  // The stub is imported in the same C array projection as the method.
  same(unsafe owner.mutableArray(), unsafe owner.__mutableArrayUnsafe())
  // expected-warning@-1 {{'__mutableArrayUnsafe()' is deprecated: renamed to 'mutableArray()'}}
  // expected-note@-2 {{use 'mutableArray()' instead}}

  same(unsafe constOwner.constArray(), unsafe constOwner.__constArrayUnsafe())
  // expected-warning@-1 {{'__constArrayUnsafe()' is deprecated: renamed to 'constArray()'}}
  // expected-note@-2 {{use 'constArray()' instead}}
}
