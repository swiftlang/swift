// A safe `@cxx @implementation` function may implement a virtual C++ method.
// Only its generated peer calls it. Swift code calls the imported method,
// which is dispatched.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}virtual.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Virtual


// Virtual methods of a foreign reference type, next to one that is not
// virtual.

extension Shape {
  @cxx @implementation
  func area(_ p: Span<Cell<CInt>>) -> CInt { sides }

  @cxx(fill) @implementation
  func fillImpl(_ p: Span<MutableCell<CInt>>) {} // expected-note{{'fillImpl' declared here}}

  @cxx @implementation
  func total(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  func total(_ p: Span<Cell<CLongLong>>) -> CLongLong { 0 }

  @cxx @implementation
  func plain(_ p: Span<Cell<CInt>>) -> CInt { 0 } // expected-note{{'plain' declared here}}
}


// An override in a subclass is marked `override`, as in any `@cxx`
// implementation. It may have the Swift name and type of the implementation
// it overrides, which Swift code cannot call.

extension Square {
  @cxx @implementation
  override func area(_ p: Span<Cell<CInt>>) -> CInt { 4 }

  @cxx(fill) @implementation
  override func fillSquare(_ p: Span<MutableCell<CInt>>) {}

  @cxx @implementation
  override func native(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  func corners(_ p: Span<Cell<CInt>>) -> CInt { 4 }
}

extension Concrete {
  @cxx @implementation
  override func pure(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A base class that is not the primary one is not a superclass in Swift.

extension Multi {
  @cxx @implementation
  func fromSecond(_ p: Span<Cell<CInt>>) -> CInt { second }
}


// Virtual methods of a value type, and an override in a derived value type,
// which is not an override in Swift.

extension Animal {
  @unsafe @cxx @implementation
  func sound(_ p: Span<Cell<CInt>>) -> CInt { legs }

  @unsafe @cxx @implementation
  mutating func feed(_ p: Span<MutableCell<CInt>>) { legs += 1 }
}

extension Dog {
  @unsafe @cxx @implementation
  func sound(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// Swift code does not see the implementation of a virtual method. It calls
// the imported method, with a pointer and a count, or its safe wrapper.

func callers(
  _ shape: Shape, _ animal: borrowing Animal, _ cells: Span<Cell<CInt>>,
  _ mutableCells: Span<MutableCell<CInt>>, _ span: Span<CInt>,
  _ p: UnsafePointer<CInt>
) -> CInt {
  // expected-error@+2{{cannot convert value of type 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>') to expected argument type 'Span<CInt>' (aka 'Span<Int32>')}}
  // expected-note@+1{{arguments to generic parameter 'Element' ('Cell<CInt>' (aka 'Cell<Int32>') and 'CInt' (aka 'Int32')) are expected to be equal}}
  _ = shape.area(cells)
  // expected-error@+1{{'fillImpl' is inaccessible due to 'internal' protection level}}
  shape.fillImpl(mutableCells)
  // expected-error@+2{{cannot convert value of type 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>') to expected argument type 'Span<CInt>' (aka 'Span<Int32>')}}
  // expected-note@+1{{arguments to generic parameter 'Element' ('Cell<CInt>' (aka 'Cell<Int32>') and 'CInt' (aka 'Int32')) are expected to be equal}}
  _ = unsafe animal.sound(cells)

  // A method that is not virtual is called directly.
  let direct = shape.plain(cells)

  return unsafe direct + shape.area(p, 1) + shape.area(span) +
    animal.sound(p, 1)
}

// Neither does an override, where `super` is the C++ method.

extension Triangle {
  @cxx(height) @implementation
  func heightImpl(_ p: Span<Cell<CInt>>) -> CInt {
    // expected-error@+2{{cannot convert value of type 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>') to expected argument type 'Span<CInt>' (aka 'Span<Int32>')}}
    // expected-note@+1{{arguments to generic parameter 'Element' ('Cell<CInt>' (aka 'Cell<Int32>') and 'CInt' (aka 'Int32')) are expected to be equal}}
    super.area(p)
  }
}


// `override` is checked against the C++ declaration.

extension Triangle {
  // expected-error@+2{{overriding declaration requires an 'override' keyword}}{{3-3=override }}
  @cxx @implementation
  func area(_ p: Span<Cell<CInt>>) -> CInt { 3 }

  // expected-error@+2{{instance method 'corners' cannot be marked 'override' because its C++ declaration does not override a base class method}}{{3-12=}}
  @cxx @implementation
  override func corners(_ p: Span<Cell<CInt>>) -> CInt { 3 }
}


// The parameters are those of the safe signature.

extension Triangle {
  // expected-error@+2{{instance method 'native' cannot implement C++ function 'native' because parameter 'p' must have type 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}}{{29-39=Span<Cell<CInt>>}}
  @cxx @implementation
  override func native(_ p: Span<CInt>) -> CInt { 0 }
}


// A method of a superclass that Swift code can call still makes a call of
// the implementation ambiguous.

extension Triangle {
  // expected-error@+2{{instance method 'plain' cannot implement C++ function 'base' because superclass 'Shape' has a method with the same name and type}}
  @cxx(base) @implementation
  func plain(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A pure virtual method cannot be implemented.

extension Abstract {
  // expected-error@+2{{instance method 'pure' cannot implement pure virtual C++ method 'pure'}}
  @cxx @implementation
  func pure(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A method of a value type should be `@unsafe`, virtual or not. Without it,
// only a warning.

extension Animal {
  // expected-warning@+3{{instance method 'unmarked' should be marked '@unsafe' to implement C++ function 'unmarked'}}{{-1:3-3=@unsafe }}
  // expected-note@+2{{C++ code may modify 'self' through another reference during the call}}
  @cxx @implementation
  func unmarked(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}
