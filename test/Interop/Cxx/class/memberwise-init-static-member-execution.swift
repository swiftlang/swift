// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-build-swift %t%{fs-sep}main.swift -I %t%{fs-sep}Inputs \
// RUN:   -cxx-interoperability-mode=default -Xcc -std=c++17 \
// RUN:   -o %t%{fs-sep}a.out
// RUN: %target-codesign %t%{fs-sep}a.out
// RUN: %target-run %t%{fs-sep}a.out
//
// REQUIRES: executable_test

// A bit-field makes the memberwise initializer's body synthesized (it has to
// call the bit-field's setter). A static data member is not a parameter of
// that initializer, and must not be assigned by its body either.

//--- Inputs/module.modulemap
module Test {
  header "test.h"
  requires cplusplus
}

//--- Inputs/test.h
struct StaticBetweenFields {
  int a : 3;
  inline static int s = 7;
  int b;
};

struct StaticAfterFields {
  int a : 3;
  int b;
  inline static int s = 7;
};

struct StaticBeforeFields {
  inline static int s = 7;
  int a : 3;
  int b;
};

//--- main.swift
import StdlibUnittest
import Test

var MemberwiseInitTestSuite = TestSuite("MemberwiseInitWithStaticMember")

MemberwiseInitTestSuite.test("static member between fields") {
  let v = StaticBetweenFields(a: 1, b: 2)
  expectEqual(1, v.a)
  expectEqual(2, v.b)
  expectEqual(7, StaticBetweenFields.s)
}

MemberwiseInitTestSuite.test("static member after fields") {
  let v = StaticAfterFields(a: 1, b: 2)
  expectEqual(1, v.a)
  expectEqual(2, v.b)
  expectEqual(7, StaticAfterFields.s)
}

MemberwiseInitTestSuite.test("static member before fields") {
  let v = StaticBeforeFields(a: 1, b: 2)
  expectEqual(1, v.a)
  expectEqual(2, v.b)
  expectEqual(7, StaticBeforeFields.s)
}

runAllTests()
