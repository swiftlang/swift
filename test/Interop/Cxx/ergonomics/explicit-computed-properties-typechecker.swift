// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -module-name main \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -typo-correction-limit 0 \
// RUN:   -I %t%{fs-sep}Inputs -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}test.h \
// RUN:   %t%{fs-sep}test.swift

//--- Inputs/module.modulemap
module Test {
  header "test.h"
  requires cplusplus
}

//--- Inputs/test.h
#pragma once

#define SWIFT_COMPUTED_PROPERTY \
  __attribute__((swift_attr("import_computed_property")))

struct FirstRecordWithX {
  int getX() const SWIFT_COMPUTED_PROPERTY { return 42; }
};

struct SecondRecordWithXUsesFirst {
  int getX() const SWIFT_COMPUTED_PROPERTY { return 21; }

  const FirstRecordWithX * getY() const { return nullptr; }
};

struct Base {
  int val = 0;
  int getX() const SWIFT_COMPUTED_PROPERTY { return val; } // #base-getX
  void setX(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct Derived : Base {};

struct DerivedShadow : Base {
  int getX() const SWIFT_COMPUTED_PROPERTY { return 99; }
};

struct PrivateBaseDerived : private Base {};

// A field and a getter of the same name are both imported, so using the name
// is ambiguous.
struct DerivedField : Base {
  int x = 0; // #derived-field-x
};

struct FieldBase {
  int x = 0; // #field-base-x
};

struct GetterOverField : FieldBase {
  int getX() const SWIFT_COMPUTED_PROPERTY { return 1; } // #getter-over-field-getX
};

struct NameClash {
  int val = 0; // #name-clash-val
  int getVal() const SWIFT_COMPUTED_PROPERTY { return val; } // #name-clash-getVal
  void setVal(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct OutOfLine {
  int val = 0;
  int getX() const SWIFT_COMPUTED_PROPERTY;
  void setX(int v) SWIFT_COMPUTED_PROPERTY;
};
inline int OutOfLine::getX() const { return val; }
inline void OutOfLine::setX(int v) { val = v; }

struct OutOfLineDerived : OutOfLine {};

template <typename T>
struct Box {
  T val;
  T getItem() const SWIFT_COMPUTED_PROPERTY { return val; }
  void setItem(T v) SWIFT_COMPUTED_PROPERTY { val = v; }
};
using IntBox = Box<int>;

struct IntBoxDerived : Box<int> {};

struct TwoGetters {
  int val = 0;
  int getNum() SWIFT_COMPUTED_PROPERTY { return val; }
  int getNum() const SWIFT_COMPUTED_PROPERTY { return val; } // #two-getters-getNum
  void setNum(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct TwoSetters {
  int val = 0;
  int getNum() const SWIFT_COMPUTED_PROPERTY { return val; } // #two-setters-getNum
  void setNum(long v) SWIFT_COMPUTED_PROPERTY { val = static_cast<int>(v); }
  void setNum(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct SetterOnly {
  int val = 0;
  void setNum(int v) SWIFT_COMPUTED_PROPERTY { val = v; } // #setter-only-setNum
};

struct TypeMismatch {
  int getVal() const SWIFT_COMPUTED_PROPERTY { return 0; }
  void setVal(double) SWIFT_COMPUTED_PROPERTY {} // #type-mismatch-setVal
};

class PrivateSetter {
  int val = 0;
  void setVal(int v) SWIFT_COMPUTED_PROPERTY { val = v; }

public:
  int getVal() const SWIFT_COMPUTED_PROPERTY { return val; }
};

class __attribute__((swift_attr("import_reference")))
      __attribute__((swift_attr("retain:immortal")))
      __attribute__((swift_attr("release:immortal"))) FRT {
public:
  virtual int getVirt() const SWIFT_COMPUTED_PROPERTY { return 1; }
  int getConcrete() const SWIFT_COMPUTED_PROPERTY { return 2; }
};

class FRTSub : public FRT {};

// FRTOverride gets its own 'virt' property, which is preferred over FRT's.
class FRTOverride : public FRT {
public:
  int getVirt() const override SWIFT_COMPUTED_PROPERTY { return 3; }
};

//--- test.swift
import Test

func test(_ val: SecondRecordWithXUsesFirst) {
  let _ = val.x
}

func testInheritance(_ d: inout Derived,
                     _ s: inout DerivedShadow,
                     _ p: PrivateBaseDerived) {
  d.x = 1
  // The getter is DerivedShadow::getX(), which hides Base::getX(); the setter
  // is the inherited Base::setX().
  s.x = 2

  _ = p.x // expected-error {{'x' is inaccessible due to 'private' protection level}}
          // expected-note@#base-getX {{'x' declared here}}
  _ = d.x
  _ = s.x
}

func testAmbiguous(_ f: inout DerivedField,
                   _ g: GetterOverField,
                   _ c: inout NameClash) {
  f.x = 1 // expected-error {{ambiguous use of 'x'}}
          // expected-note@#base-getX {{found this candidate in module 'Test'}}
          // expected-note@#derived-field-x {{found this candidate in module 'Test'}}

  _ = f.x // expected-error {{ambiguous use of 'x'}}
          // expected-note@#base-getX {{found this candidate in module 'Test'}}
          // expected-note@#derived-field-x {{found this candidate in module 'Test'}}

  _ = g.x // expected-error {{ambiguous use of 'x'}}
          // expected-note@#field-base-x {{found this candidate in module 'Test'}}
          // expected-note@#getter-over-field-getX {{found this candidate in module 'Test'}}

  c.val = 1 // expected-error {{ambiguous use of 'val'}}
            // expected-note@#name-clash-val {{found this candidate in module 'Test'}}
            // expected-note@#name-clash-getVal {{found this candidate in module 'Test'}}

  _ = c.val // expected-error {{ambiguous use of 'val'}}
            // expected-note@#name-clash-val {{found this candidate in module 'Test'}}
            // expected-note@#name-clash-getVal {{found this candidate in module 'Test'}}
}

func testOutOfLine(_ o: inout OutOfLine,
                   _ d: inout OutOfLineDerived) {
  o.x = 1
  _ = o.x
  d.x = 2
  _ = d.x
}

func testTemplate(_ b: inout IntBox,
                  _ d: inout IntBoxDerived) {
  b.item = 1
  _ = b.item 
  d.item = 2
  _ = d.item
}

func testUnavailable(_ g: TwoGetters,
                     _ s: TwoSetters,
                     _ o: SetterOnly) {
  _ = g.num // expected-error {{'num' is unavailable: C++ type has multiple getters for this property}}
            // expected-note@#two-getters-getNum {{'num' has been explicitly marked unavailable here}}
  _ = s.num // expected-error {{'num' is unavailable: C++ type has multiple setters for this property}}
            // expected-note@#two-setters-getNum {{'num' has been explicitly marked unavailable here}}
  _ = o.num // expected-error {{'num' is unavailable: C++ setter has no corresponding getter}}
            // expected-note@#setter-only-setNum {{'num' has been explicitly marked unavailable here}}
}

func testSetter(_ m: inout TypeMismatch,
                _ p: inout PrivateSetter) {
  m.val = 1 // expected-error {{setter for 'val' is unavailable: C++ setter does not take the getter's return type}}
            // expected-note@#type-mismatch-setVal {{explicitly marked unavailable here}}
  _ = m.val
  p.val = 1 // expected-error {{cannot assign to property: 'val' setter is inaccessible}}
  _ = p.val
}

func testFRT(_ f: FRT,
             _ sub: FRTSub,
             _ o: FRTOverride) {
  _ = f.virt
  _ = f.concrete
  _ = sub.virt
  _ = sub.concrete
  _ = o.virt
  _ = o.concrete
}
