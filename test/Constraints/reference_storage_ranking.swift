// RUN: %target-typecheck-verify-swift

// Two members with the same name are compared by the types of their values. The
// storage types of 'weak' and 'unowned' variables can't be matched.

class A {}
class B {}

class Base {
  weak var weakProp: A? // expected-note {{attempt to override property here}} expected-note {{found this candidate}}
  unowned var unownedProp: A // expected-note {{attempt to override property here}} expected-note {{found this candidate}}
  unowned(unsafe) var unsafeProp: A // expected-note {{attempt to override property here}} expected-note {{found this candidate}}

  init(a: A) {
    unownedProp = a
    unsafeProp = a
  }
}

class Derived : Base {
  weak var weakProp: B? // expected-error {{property 'weakProp' with type 'B?' cannot override a property with type 'A?'}} expected-note {{found this candidate}}
  unowned var unownedProp: B // expected-error {{property 'unownedProp' with type 'B' cannot override a property with type 'A'}} expected-note {{found this candidate}}
  unowned(unsafe) var unsafeProp: B // expected-error {{property 'unsafeProp' with type 'B' cannot override a property with type 'A'}} expected-note {{found this candidate}}

  init(a: A, b: B) {
    unownedProp = b
    unsafeProp = b
    super.init(a: a)
  }
}

func test(_ value: Derived) {
  _ = value.weakProp // expected-error {{ambiguous use of 'weakProp'}}
  _ = value.unownedProp // expected-error {{ambiguous use of 'unownedProp'}}
  _ = value.unsafeProp // expected-error {{ambiguous use of 'unsafeProp'}}
}
