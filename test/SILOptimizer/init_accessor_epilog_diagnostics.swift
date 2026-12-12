// RUN: %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %s -o /dev/null -enable-sil-opaque-values

// DI's diagnostics for `initializes` properties that an init accessor body
// doesn't initialize. Under opaque values each such property is a local slot,
// and the epilog loads it to return its value: directly for one property,
// through a `tuple` for several, with `load [take]` for a non-trivial or
// address-only type. DI must not count that load as a use, so both modes give
// the same diagnostics: "not initialized by init accessor" for a missing
// initialization, and only the body's own uses otherwise.

struct Trivial {
  var a: Int
  var b: Int // expected-note {{variable defined here}}
  var c: Int

  var never: Int {
    @storageRestrictions(initializes: a)
    init {} // expected-error {{property 'a' not initialized by init accessor}}
    get { a }
  }

  var half: (Int, Int) {
    @storageRestrictions(initializes: a, b)
    init { // expected-error {{property 'b' not initialized by init accessor}}
      a = newValue.0
    }
    get { (a, b) }
  }

  var somePaths: Int {
    @storageRestrictions(initializes: c)
    init { // expected-error {{property 'c' not initialized by init accessor}}
      if newValue > 0 { c = newValue }
    }
    get { c }
  }

  var earlyReturn: Int {
    @storageRestrictions(initializes: c)
    init { // expected-error {{property 'c' not initialized by init accessor}}
      if newValue < 0 { return }
      c = newValue
    }
    get { c }
  }

  // Only the read is reported, not also the epilog's load.
  var readBeforeInit: Int {
    @storageRestrictions(initializes: b)
    init {
      print(b) // expected-error {{variable 'b' used before being initialized}}
    }
    get { b }
  }

  var ok: (Int, Int) {
    @storageRestrictions(initializes: a, b)
    init {
      a = newValue.0
      b = newValue.1
      print(a, b)
    }
    get { (a, b) }
  }
}

struct NonTrivial {
  var s: String // expected-note {{variable defined here}}
  var t: String
  var pair: (Int, String)

  var never: String {
    @storageRestrictions(initializes: s)
    init {} // expected-error {{property 's' not initialized by init accessor}}
    get { s }
  }

  var half: (String, String) {
    @storageRestrictions(initializes: s, t)
    init { // expected-error {{property 't' not initialized by init accessor}}
      s = newValue.0
    }
    get { (s, t) }
  }

  // A tuple-typed property is reported by its first element.
  var tupleTyped: (Int, String) {
    @storageRestrictions(initializes: pair)
    init {} // expected-error {{property 'pair.0' not initialized by init accessor}}
    get { pair }
  }

  var readBeforeInit: String {
    @storageRestrictions(initializes: s)
    init {
      print(s) // expected-error {{variable 's' used before being initialized}}
    }
    get { s }
  }
}

struct Generic<T> {
  var x: T
  var y: T

  var never: T {
    @storageRestrictions(initializes: x)
    init {} // expected-error {{property 'x' not initialized by init accessor}}
    get { x }
  }

  var half: (T, T) {
    @storageRestrictions(initializes: x, y)
    init { // expected-error {{property 'y' not initialized by init accessor}}
      x = newValue.0
    }
    get { (x, y) }
  }

  var ok: (T, T) {
    @storageRestrictions(initializes: x, y)
    init {
      x = newValue.0
      y = newValue.1
    }
    get { (x, y) }
  }
}

// A tuple-typed `initializes` property is checked element by element at
// every return, so a partly initialized one is reported by its missing
// element.
struct PartialTuple<T> {
  var a: Int
  var pair: (Int, String)
  var generic: (T, T)

  var second: (Int, String) {
    @storageRestrictions(initializes: pair)
    init { // expected-error {{property 'pair.1' not initialized by init accessor}}
      pair.0 = newValue.0
    }
    get { pair }
  }

  var someElements: (Int, String) {
    @storageRestrictions(initializes: pair)
    init { // expected-error {{property 'pair.1' not initialized by init accessor}}
      pair.0 = newValue.0
      if newValue.0 > 0 { pair.1 = newValue.1 }
    }
    get { pair }
  }

  var withOther: (Int, (Int, String)) {
    @storageRestrictions(initializes: a, pair)
    init { // expected-error {{property 'pair.1' not initialized by init accessor}}
      a = newValue.0
      pair.0 = newValue.1.0
    }
    get { (a, pair) }
  }

  var genericFirst: (T, T) {
    @storageRestrictions(initializes: generic)
    init { // expected-error {{property 'generic.0' not initialized by init accessor}}
      generic.1 = newValue.1
    }
    get { generic }
  }

  var elementwise: (Int, String) {
    @storageRestrictions(initializes: pair)
    init {
      pair.1 = newValue.1
      pair.0 = newValue.0
    }
    get { pair }
  }
}
