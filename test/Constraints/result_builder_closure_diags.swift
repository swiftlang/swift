// RUN: %target-typecheck-verify-swift

// A closure that a result builder transforms isn't always inside of a value
// declaration. Diagnosing a requirement failure in such a closure used to
// crash.

protocol P {}
struct X: P {}

struct Pair<A, B> {}
extension Pair: P where A: P, B: P {}
// expected-note@-1 7 {{requirement from conditional conformance of 'Pair<(), X>' to 'P'}}
// expected-note@-2 {{requirement from conditional conformance of 'Pair<Int, X>' to 'P'}}

@resultBuilder
struct Builder {
  static func buildBlock<A>(_ a: A) -> A { a }
  static func buildBlock<A, B>(_ a: A, _ b: B) -> Pair<A, B> { Pair() }
}

func void() {}
func build(@Builder _: () -> any P) -> Int { 0 }

struct Properties {
  let stored = build {
    void() // expected-error {{type '()' cannot conform to 'P'}} expected-note {{only concrete types such as structs, enums and classes can conform to protocols}}
    X()
  }

  static let shared = build {
    void() // expected-error {{type '()' cannot conform to 'P'}} expected-note {{only concrete types such as structs, enums and classes can conform to protocols}}
    X()
  }

  lazy var delayed = build {
    void() // expected-error {{type '()' cannot conform to 'P'}} expected-note {{only concrete types such as structs, enums and classes can conform to protocols}}
    X()
  }

  let nominal = build {
    0 // expected-error {{protocol 'P' requires that 'Int' conform to 'P'}}
    X()
  }
}

func defaultArgument(
  _: Int = build {
    void() // expected-error {{type '()' cannot conform to 'P'}} expected-note {{only concrete types such as structs, enums and classes can conform to protocols}}
    X()
  }
) {}

_ = build {
  void() // expected-error {{type '()' cannot conform to 'P'}} expected-note {{only concrete types such as structs, enums and classes can conform to protocols}}
  X()
}

@freestanding(declaration)
macro Declare(@Builder _: () -> any P) = #externalMacro(module: "None", type: "None")
// expected-warning@-1 {{external macro implementation type 'None.None' could not be found for macro 'Declare'; plugin for module 'None' not found}}

#Declare {
  void() // expected-error {{type '()' cannot conform to 'P'}} expected-note {{only concrete types such as structs, enums and classes can conform to protocols}}
  X()
}

@resultBuilder
struct ArrayBuilder {
  static func buildBlock<T>(_ value: T) -> [T] { [value] }
}

func buildArray(@ArrayBuilder _: () -> any Equatable) -> Int { 0 }

struct OneStatement {
  let stored = buildArray {
    void() // expected-error {{type '()' cannot conform to 'Equatable'}} expected-note {{only concrete types such as structs, enums and classes can conform to protocols}} expected-note {{requirement from conditional conformance of '[()]' to 'Equatable'}}
  }
}

func inFunction() {
  _ = build {
    void() // expected-error {{type '()' cannot conform to 'P'}} expected-note {{only concrete types such as structs, enums and classes can conform to protocols}}
    X()
  }
}
