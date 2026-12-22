// RUN: %target-swift-frontend -emit-sil -verify %s

// rdar://problem/29716016 - Check that we properly enforce DI on `let`
// variables and class properties.

protocol P { }

extension P {
  mutating func foo() {}
  var bar: Int { get { return 0 } set {} }
}

class ImmutableP {
  let field: P // expected-note* {{change 'let' to 'var' to make it mutable}}

  init(field: P) {
    self.field = field
    self.field.bar = 4 // expected-error{{cannot mutate property 'bar' of immutable value 'self.field'}}
  }
}

func immutableP(field: P) {
  let x: P // expected-note* {{change 'let' to 'var' to make it mutable}}

  x = field
  x.bar = 4 // expected-error{{cannot mutate property 'bar' of immutable value 'x'}}
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -verify %s
