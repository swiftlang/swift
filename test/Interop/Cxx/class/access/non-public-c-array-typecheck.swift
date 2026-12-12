// Tests that the type checker can distinguish between a property hidden because
// it's the wrong C array projection and a property hidden for other reasons.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unrelated %t/typecheck.swift -I %t/include -cxx-interoperability-mode=default -enable-experimental-feature ImportNonPublicCxxMembers
// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unrelated %t/typecheck.swift -I %t/include -cxx-interoperability-mode=default -enable-experimental-feature ImportNonPublicCxxMembers -enable-experimental-feature ModernImportedCArrays -target %target-has-inline-array-triple
// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unrelated %t/typecheck.swift -I %t/include -cxx-interoperability-mode=default -enable-experimental-feature ImportNonPublicCxxMembers -enable-experimental-feature ModernImportedCArraysOnly -target %target-has-inline-array-triple

// REQUIRES: swift_feature_ImportNonPublicCxxMembers
// REQUIRES: swift_feature_ModernImportedCArrays
// REQUIRES: swift_feature_ModernImportedCArraysOnly

//--- include/module.modulemap
module CArrays {
  header "c-arrays.h"
  requires cplusplus
  export *
}

//--- include/c-arrays.h
struct Members {
private:
  int privateArray[4];
protected:
  int protectedArray[4];
public:
  int publicArray[4];
};

struct Base {
  int baseArray[4];
};

struct PrivateDerived : private Base {};

//--- typecheck.swift
import CArrays

func testMember(members: Members, derived: PrivateDerived) {
  _ = members.publicArray

  _ = members.privateArray
  // expected-error@-1 {{'privateArray' is inaccessible due to 'private' protection level}}
  _ = members.protectedArray
  // expected-error@-1 {{'protectedArray' is inaccessible due to 'private' protection level}}
  _ = derived.baseArray
  // expected-error@-1 {{'baseArray' is inaccessible due to 'private' protection level}}
}

extension Members {
  func testUnqualified() {
    _ = publicArray

    _ = privateArray
    // expected-error@-1 {{'privateArray' is inaccessible due to 'private' protection level}}
    _ = protectedArray
    // expected-error@-1 {{'protectedArray' is inaccessible due to 'private' protection level}}
  }
}

extension PrivateDerived {
  func testUnqualified() {
    _ = baseArray
    // expected-error@-1 {{'baseArray' is inaccessible due to 'private' protection level}}
  }
}
