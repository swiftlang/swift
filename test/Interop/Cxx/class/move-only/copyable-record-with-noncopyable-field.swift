// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-sil -verify -o /dev/null -I %t%{fs-sep}Inputs \
// RUN:   -cxx-interoperability-mode=default %t%{fs-sep}test.swift \
// RUN:   -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}test.h

//--- Inputs/module.modulemap
module Test {
  header "test.h"
  requires cplusplus
}

//--- Inputs/test.h
struct NonCopyable {
  NonCopyable() = default;
  NonCopyable(const NonCopyable &) = delete;
  NonCopyable(NonCopyable &&) = default;
};

// The user-defined copy constructor makes these records Copyable in Swift even
// though their field is not.
struct Outer {
  Outer() = default;
  Outer(const Outer &other) : y(other.y) {}
  ~Outer() {}
  NonCopyable field;
  int y = 0;
};

struct __attribute__((swift_attr("@frozen"))) FrozenTrivialDestructor {
  FrozenTrivialDestructor() = default;
  FrozenTrivialDestructor(const FrozenTrivialDestructor &other) : y(other.y) {}
  NonCopyable field;
  int y = 0;
};

//--- test.swift
import Test

func borrowNC(_ x: borrowing NonCopyable) {}
func takeNC(_ x: consuming NonCopyable) {}

func borrowingReadCopyableField(_ v: borrowing Outer) -> Int32 { v.y }
func borrowingBorrowNoncopyableField(_ v: borrowing Outer) { borrowNC(v.field) }
func borrowingCopyWholeValue(_ v: borrowing Outer) -> Outer { copy v }

func consumingReadCopyableField(_ v: consuming Outer) -> Int32 { v.y }
func consumingBorrowNoncopyableField(_ v: consuming Outer) { borrowNC(v.field) }
func consumingCopyWholeValue(_ v: consuming Outer) -> Outer { copy v }

func consumingConsumeNoncopyableField(_ v: consuming Outer) {
  takeNC(v.field) // expected-error {{cannot partially consume 'v' of non-frozen type 'Outer' imported from 'Test'}}
}

func borrowingConsumeNoncopyableField(_ v: borrowing Outer) { // expected-error {{'v' is borrowed and cannot be consumed}}
  takeNC(v.field) // expected-note {{consumed here}}
}

func consumingConsumeNoncopyableField(_ v: consuming FrozenTrivialDestructor) {
  takeNC(v.field)
}
