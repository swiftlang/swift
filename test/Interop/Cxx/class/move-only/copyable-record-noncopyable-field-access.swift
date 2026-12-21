// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-sil -verify -o /dev/null -I %t%{fs-sep}Inputs \
// RUN:   -cxx-interoperability-mode=default %t%{fs-sep}test.swift

//--- Inputs/module.modulemap
module Test {
  header "test.h"
  requires cplusplus
}

//--- Inputs/test.h
struct Loadable {
  Loadable() = default;
  Loadable(const Loadable &) = delete;
  Loadable(Loadable &&) = default;
};

struct AddressOnly {
  AddressOnly() {}
  AddressOnly(const AddressOnly &) = delete;
  AddressOnly(AddressOnly &&) {}
  ~AddressOnly() {}
};

// The user-defined copy constructor makes this record Copyable in Swift even
// though its fields are not.
struct Outer {
  Outer() = default;
  Outer(const Outer &other) : y(other.y) {}
  Loadable loadable;
  AddressOnly addressOnly;
  int y = 0;
};

//--- test.swift
import Test

func borrow<T: ~Copyable>(_ x: borrowing T) {}
func take<T: ~Copyable>(_ x: consuming T) {}
func mutate(_ v: inout Outer) {
  v.loadable = Loadable()
  v.addressOnly = AddressOnly()
}

func borrowFields(_ v: Outer) {
  borrow(v.loadable)
  borrow(v.addressOnly)
}
func borrowFieldsOfVar() {
  var v = Outer()
  v.y = 1
  borrow(v.loadable)
  borrow(v.addressOnly)
}
func borrowFieldsInClosure(_ v: Outer) -> () -> Void {
  { borrow(v.loadable); borrow(v.addressOnly) }
}
func assignFieldsOfVar() {
  var v = Outer()
  v.loadable = Loadable()
  v.addressOnly = AddressOnly()
  v.y = 1
}

func takeFieldsOfVar() {
  var v = Outer()
  v.y = 1
  take(v.loadable) // expected-error {{cannot consume non-'Copyable' stored property 'v.loadable' of a 'Copyable' struct}}
  take(v.addressOnly) // expected-error {{cannot consume non-'Copyable' stored property 'v.addressOnly' of a 'Copyable' struct}}
}
func takeFieldsOfInout(_ v: inout Outer) {
  take(v.loadable) // expected-error {{cannot consume non-'Copyable' stored property 'v.loadable' of a 'Copyable' struct}}
  take(v.addressOnly) // expected-error {{cannot consume non-'Copyable' stored property 'v.addressOnly' of a 'Copyable' struct}}
}
func takeFieldsOfLet() {
  let v = Outer()
  take(v.loadable) // expected-error {{cannot consume non-'Copyable' stored property 'v.loadable' of a 'Copyable' struct}}
  take(v.addressOnly) // expected-error {{cannot consume non-'Copyable' stored property 'v.addressOnly' of a 'Copyable' struct}}
}
func takeFieldsOfParam(_ v: Outer) {
  take(v.loadable) // expected-error {{cannot consume non-'Copyable' stored property 'v.loadable' of a 'Copyable' struct}}
  take(v.addressOnly) // expected-error {{cannot consume non-'Copyable' stored property 'v.addressOnly' of a 'Copyable' struct}}
}
func takeFieldsInClosure(_ v: Outer) -> () -> Void {
  { take(v.loadable); take(v.addressOnly) } // expected-error {{cannot consume non-'Copyable' stored property 'v.loadable' of a 'Copyable' struct}} expected-error {{cannot consume non-'Copyable' stored property 'v.addressOnly' of a 'Copyable' struct}}
}

func assignFieldsThroughOptional(_ x: inout Outer?) {
  x!.loadable = Loadable()
  x?.addressOnly = AddressOnly()
}

func makeOuter() -> Outer { Outer() }
func takeFieldsOfTemporary() {
  take(makeOuter().loadable) // expected-error {{cannot consume non-'Copyable' stored property 'loadable' of a 'Copyable' struct}}
  take(makeOuter().addressOnly) // expected-error {{cannot consume non-'Copyable' stored property 'addressOnly' of a 'Copyable' struct}}
}
func takeFieldsOfTupleElement(_ t: (Outer, Int)) {
  take(t.0.loadable) // expected-error {{cannot consume non-'Copyable' stored property 'loadable' of a 'Copyable' struct}}
  take(t.0.addressOnly) // expected-error {{cannot consume non-'Copyable' stored property 'addressOnly' of a 'Copyable' struct}}
}
