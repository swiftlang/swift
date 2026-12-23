// RUN: %target-swift-frontend -typecheck -verify %s -module-name main \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -typo-correction-limit 0 \
// RUN:   -I %S%{fs-sep}Inputs \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}computed-properties-from-getters-setters.h

import ComputedPropertiesFromGettersSetters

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
          // expected-note@#base-getX {{found this candidate in module 'ComputedPropertiesFromGettersSetters'}}
          // expected-note@#derived-field-x {{found this candidate in module 'ComputedPropertiesFromGettersSetters'}}

  _ = f.x // expected-error {{ambiguous use of 'x'}}
          // expected-note@#base-getX {{found this candidate in module 'ComputedPropertiesFromGettersSetters'}}
          // expected-note@#derived-field-x {{found this candidate in module 'ComputedPropertiesFromGettersSetters'}}

  _ = g.x // expected-error {{ambiguous use of 'x'}}
          // expected-note@#field-base-x {{found this candidate in module 'ComputedPropertiesFromGettersSetters'}}
          // expected-note@#getter-over-field-getX {{found this candidate in module 'ComputedPropertiesFromGettersSetters'}}

  c.val = 1 // expected-error {{ambiguous use of 'val'}}
            // expected-note@#name-clash-val {{found this candidate in module 'ComputedPropertiesFromGettersSetters'}}
            // expected-note@#name-clash-getVal {{found this candidate in module 'ComputedPropertiesFromGettersSetters'}}

  _ = c.val // expected-error {{ambiguous use of 'val'}}
            // expected-note@#name-clash-val {{found this candidate in module 'ComputedPropertiesFromGettersSetters'}}
            // expected-note@#name-clash-getVal {{found this candidate in module 'ComputedPropertiesFromGettersSetters'}}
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
                _ p: inout PrivateSetter,
                _ n: inout NonVoidSetter) {
  m.val = 1 // expected-error {{setter for 'val' is unavailable: C++ setter does not take the getter's return type}}
            // expected-note@#type-mismatch-setVal {{explicitly marked unavailable here}}
  _ = m.val
  p.val = 1 // expected-error {{cannot assign to property: 'val' setter is inaccessible}}
  _ = p.val
  n.num = 1 // expected-error {{cannot assign to property: 'num' is a get-only property}}
  _ = n.num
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
