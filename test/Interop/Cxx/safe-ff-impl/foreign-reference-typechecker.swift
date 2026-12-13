// A safe `@cxx @implementation` function may implement a method of a C++
// foreign reference type that is not virtual.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}foreign-reference.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import ForeignReference


// `self` is the object, not a copy of it and not exclusive access to it, so
// the implementation need not be `@unsafe`. A method that is not const is not
// `mutating` either.

extension Counter {
  @cxx @implementation
  func sum(_ p: Span<Cell<CInt>>) -> CInt { value }

  @cxx @implementation
  func add(_ p: Span<Cell<CInt>>) { value += 1 }

  @cxx @implementation
  func fill(_ p: Span<MutableCell<CInt>>) {}

  @cxx(weighted) @implementation
  func scale(values p: Span<Cell<CInt>>, by weight: CInt) -> CInt { 0 }

  @cxx @implementation
  func total(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  func total(_ p: Span<Cell<CLongLong>>) -> CLongLong { 0 }
}


// A pointer that may escape is a buffer pointer.

extension Counter {
  @cxx @implementation
  func stored(_ p: UnsafeBufferPointer<CInt>) -> CInt { value }
}


// An object of the class next to a span is spelled as in any `@cxx`
// implementation. A reference to one is the object too.

extension Counter {
  @cxx @implementation
  func join(_ p: Span<Cell<CInt>>, _ other: Counter) -> CInt { other.value }

  @cxx @implementation
  func joinNullable(_ p: Span<Cell<CInt>>, _ other: Counter?) -> CInt { 0 }

  @cxx @implementation
  func joinReference(_ p: Span<Cell<CInt>>, _ other: borrowing Counter) -> CInt {
    other.value
  }
}


// A reference to an object of a value type requires `@unsafe`, as in any
// `@cxx` implementation.

extension Counter {
  @unsafe @cxx @implementation
  func scaled(_ p: Span<Cell<CInt>>, _ widget: borrowing Widget) -> CInt { 0 }

  // expected-error@+2{{instance method 'scaledSafely' must be marked '@unsafe' to implement C++ function 'scaledSafely'}}{{-1:3-3=@unsafe }}
  @cxx @implementation
  func scaledSafely(
    _ p: Span<Cell<CInt>>,
    _ widget: borrowing Widget // expected-note{{C++ callers may modify parameter 'widget' through another reference during the call}}
  ) -> CInt { 0 }
}


// A result of the class must be returned retained (+1), as from any `@cxx`
// implementation.

extension Counter {
  @cxx @implementation
  func retained(_ p: Span<Cell<CInt>>) -> Counter { self }

  @cxx @implementation
  func nullableRetained(_ p: Span<Cell<CInt>>) -> Counter? { nil }

  @cxx @implementation
  static func larger(
    _ p: Span<Cell<CInt>>, _ first: Counter, _ second: Counter
  ) -> Counter { first }

  // expected-error@+2{{instance method 'unretained' cannot implement C++ function 'unretained' because it returns a foreign reference type unretained ('SWIFT_RETURNS_UNRETAINED'), which is not yet supported}}
  @cxx @implementation
  func unretained(_ p: Span<Cell<CInt>>) -> Counter { self }

  // expected-error@+2{{instance method 'unannotated' cannot implement C++ function 'unannotated' because it returns a foreign reference type without a 'SWIFT_RETURNS_RETAINED' annotation, which is not yet supported}}
  @cxx @implementation
  func unannotated(_ p: Span<Cell<CInt>>) -> Counter { self }
}


// A const and a non-const overload have the same safe signature and cannot be
// told apart by `mutating`, which a class does not have.

extension Counter {
  // expected-error@+1{{instance method 'adjust' could implement any of several imported overloads of 'adjust' that have the same safe-interop signature}}
  @cxx @implementation
  func adjust(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A result of an immortal foreign reference type needs no ownership
// annotation.

extension Singleton {
  @cxx @implementation
  func sum(_ p: Span<Cell<CInt>>) -> CInt { value }

  @cxx @implementation
  func itself(_ p: Span<Cell<CInt>>) -> Singleton { self }
}


// Virtual methods are not supported yet, and a pure virtual method cannot be
// implemented. A method that is not virtual, of the same class, can.

extension Polymorphic {
  // expected-error@+2{{safe-interop '@implementation' of instance method 'virtualSum' does not support virtual methods yet}}
  @cxx @implementation
  func virtualSum(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+2{{instance method 'pureSum' cannot implement pure virtual C++ method 'pureSum'}}
  @cxx @implementation
  func pureSum(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  func plainSum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A method of a base class is implemented in an extension of the base class.
// Swift code reaches it through a subclass.

extension Base {
  @cxx @implementation
  func inherited(_ p: Span<Cell<CInt>>) -> CInt { value }
}

extension Derived {
  @cxx @implementation
  func own(_ p: Span<Cell<CInt>>) -> CInt { inherited(p) }

  // expected-error@+1{{could not find imported function 'baseOnly' matching instance method 'baseOnly'; make sure you import the module or header that declares it}}
  @cxx @implementation
  func baseOnly(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

func callInherited(_ derived: Derived, _ p: Span<Cell<CInt>>) -> CInt {
  derived.inherited(p)
}


// `override` is checked against the C++ declaration, as for any `@cxx`
// implementation, and a method that is not virtual overrides nothing.

extension Derived {
  // expected-error@+2{{instance method 'notAnOverride' cannot be marked 'override' because its C++ declaration does not override a base class method}}{{3-12=}}
  @cxx @implementation
  override func notAnOverride(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A safe implementation is a method in Swift, where a method declared in an
// extension cannot be overridden. One that implements a method hiding a
// method of a base class needs a name of its own.

extension Base {
  @cxx @implementation
  func hidden(_ p: Span<Cell<CInt>>) -> CInt { 0 } // expected-note{{'hidden' declared here}}

  @cxx @implementation
  func hiddenToo(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  static func shared(_ p: Span<Cell<CInt>>) -> CInt { 0 } // expected-note{{'shared' declared here}}
}

extension Derived {
  // expected-error@+2{{instance method 'hidden' cannot implement C++ function 'hidden' because superclass 'Base' has a method with the same name and type}}
  @cxx @implementation
  func hidden(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx(hiddenToo) @implementation
  func hiddenTooInDerived(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+2{{static method 'shared' cannot implement C++ function 'shared' because superclass 'Base' has a method with the same name and type}}
  @cxx @implementation
  static func shared(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}
