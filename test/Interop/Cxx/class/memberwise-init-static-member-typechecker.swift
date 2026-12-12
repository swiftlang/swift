// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -suppress-notes \
// RUN:   -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default \
// RUN:   -Xcc -std=c++17 %t%{fs-sep}test.swift

// A static data member is not storage of the record, so it must not get an
// initializer of its own, nor make the record look like it has fields.

//--- Inputs/module.modulemap
module Test {
  header "test.h"
  requires cplusplus
}

//--- Inputs/test.h
struct OnlyStaticMember {
  inline static int s = 7;
};

union UnionWithStaticMember {
  int x;
  inline static int s = 7;
};

//--- test.swift
import Test

func onlyStaticMember() {
  _ = OnlyStaticMember()
  _ = OnlyStaticMember.s
}

func unionWithStaticMember() {
  _ = UnionWithStaticMember()
  _ = UnionWithStaticMember(x: 1)
  _ = UnionWithStaticMember.s
}
