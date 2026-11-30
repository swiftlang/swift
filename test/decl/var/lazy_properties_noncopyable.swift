// RUN: %target-typecheck-verify-swift -parse-as-library

// https://github.com/swiftlang/swift/issues/91226

struct NC: ~Copyable {}

struct NoncopyableStruct: ~Copyable {
  lazy var a: NC = NC() // expected-error {{'lazy' cannot be used with non-'Copyable' type 'NC'}} {{3-8=}}
  lazy var b = NC() // expected-error {{'lazy' cannot be used with non-'Copyable' type 'NC'}} {{3-8=}}
  lazy var c: NC? = nil // expected-error {{'lazy' cannot be used with non-'Copyable' type 'NC?'}} {{3-8=}}
  lazy var d: Int = 0
  lazy var e: NC // expected-error {{lazy properties must have an initializer}}
}

struct CopyableStruct { // expected-note {{consider adding '~Copyable' to struct 'CopyableStruct'}}
  lazy var a: NC = NC()
  // expected-error@-1 {{'lazy' cannot be used with non-'Copyable' type 'NC'}}
  // expected-error@-2 {{stored property '$__lazy_storage_$_a' of 'Copyable'-conforming struct 'CopyableStruct' has non-'Copyable' type 'NC?'}}
}

class Class {
  lazy var a: NC = NC() // expected-error {{'lazy' cannot be used with non-'Copyable' type 'NC'}} {{3-8=}}
  lazy var b: Int = 0
}

actor Actor {
  lazy var a: NC = NC() // expected-error {{'lazy' cannot be used with non-'Copyable' type 'NC'}} {{3-8=}}
}

enum Enum {
  static lazy var a: NC = NC()
  // expected-error@-1 {{'lazy' cannot be used with non-'Copyable' type 'NC'}}
  // expected-error@-2 {{'lazy' cannot be used on an already-lazy global}}
}

lazy var global: NC = NC()
// expected-error@-1 {{'lazy' cannot be used with non-'Copyable' type 'NC'}}
// expected-error@-2 {{'lazy' cannot be used on an already-lazy global}}

struct Generic<T: ~Copyable>: ~Copyable {
  var make: () -> T
  lazy var a: T = make() // expected-error {{'lazy' cannot be used with non-'Copyable' type 'T'}} {{3-8=}}
}

struct CopyableGeneric<T> {
  var make: () -> T
  lazy var a: T = make()
}

struct Box<T: ~Copyable>: ~Copyable {}
extension Box: Copyable where T: Copyable {}

struct ConditionallyCopyable: ~Copyable {
  lazy var a: Box<Int> = Box()
  lazy var b: Box<NC> = Box() // expected-error {{'lazy' cannot be used with non-'Copyable' type 'Box<NC>'}} {{3-8=}}
}

struct ConditionallyCopyableGeneric<T: ~Copyable>: ~Copyable {
  lazy var a: Box<T> = Box() // expected-error {{'lazy' cannot be used with non-'Copyable' type 'Box<T>'}} {{3-8=}}
}

struct ConditionallyCopyableCopyableGeneric<T> {
  lazy var a: Box<T> = Box()
}

func local() {
  lazy var a: NC = NC() // expected-error {{'lazy' cannot be used with non-'Copyable' type 'NC'}} {{3-8=}}
  lazy var b: Int = 0
  _ = b
}

func localComputed() {
  lazy var a: NC { NC() }
  // expected-error@-1 {{lazy properties must have an initializer}}
  // expected-error@-2 {{'lazy' cannot be used on a computed property}}
}

func localGeneric<T: ~Copyable>(_ make: () -> T) {
  lazy var a: T = make() // expected-error {{'lazy' cannot be used with non-'Copyable' type 'T'}} {{3-8=}}
}

func localInClosure() {
  _ = {
    lazy var a: NC = NC() // expected-error {{'lazy' cannot be used with non-'Copyable' type 'NC'}} {{5-10=}}
    lazy var b = 0
    return b
  }
}

func localTypeInClosure() {
  _ = {
    struct Local: ~Copyable {
      lazy var a: NC = NC() // expected-error {{'lazy' cannot be used with non-'Copyable' type 'NC'}} {{7-12=}}
      lazy var b = 0
    }
  }
}

func use() {
  var s = NoncopyableStruct()
  _ = s.a
  let c = Class()
  _ = c.a
}
