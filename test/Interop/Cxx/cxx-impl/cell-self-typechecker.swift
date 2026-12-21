// The `this` of a method of a C++ value type spelled as a `Ref` of a
// `MutableCell` or of a `Cell`: the implementation is declared in an
// extension of that `Ref`.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_feature_CxxImplementation

import CellSelf


// A non-const method is implemented in an extension of
// `Ref<MutableCell<T>>`, a const one in an extension of `Ref<Cell<T>>`,
// without `@unsafe`.

extension Ref<MutableCell<Counter>> {
  @cxx @implementation
  func absorbTwice(_ x: Ref<Cell<CInt>>) { // expected-note{{'absorbTwice' declared here}}
    value.value.count = value.value.count &+ x.value.value
    value.value.count = value.value.count &+ x.value.value
  }

  // The non-const overload of a pair.
  @cxx @implementation
  func which() -> CInt { 1 }

  // Overloads are selected by parameter type.
  @cxx @implementation
  func bump(_ by: CInt) { value.value.count &+= by }

  @cxx @implementation
  func bump(_ by: Double) { value.value.count &+= CInt(by) }

  // The Swift name is free.
  @cxx(renamedTarget) @implementation
  func renamed() {}

  // A parameter may be a cell of the same type.
  @cxx @implementation
  func absorb(_ other: Ref<Cell<Counter>>) {
    value.value.count &+= other.value.value.count
  }
}

// The extension may bind `Value` with a `where` clause.
extension Ref where Value == Cell<Counter> {
  @cxx @implementation
  func addTwice(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ value.value.count
    x.value.value = x.value.value &+ value.value.count
  }

  @cxx @implementation
  func readAroundCallback(_ f: @convention(c) () -> Void) -> CInt {
    let first = value.value.count
    f()
    return first &* 100 &+ value.value.count
  }

  // The const overload of a pair.
  @cxx @implementation
  func which() -> CInt { 0 }
}

// Member operators.
extension Ref<MutableCell<Vector>> {
  @cxx(`operator+=`) @implementation
  func add(_ rhs: Ref<Cell<Vector>>) -> UnsafeMutablePointer<Vector> {
    value.value.x &+= rhs.value.value.x
    return unsafe value.withUnsafeMutablePointer { unsafe $0 }
  }
}

extension Ref<Cell<Vector>> {
  @cxx(`operator==`) @implementation
  func equals(_ rhs: Ref<Cell<Vector>>) -> Bool {
    value.value.x == rhs.value.value.x
  }
}

// An indirect result.
extension Ref<Cell<Holder>> {
  @cxx @implementation
  func spread(_ k: CInt) -> Triple {
    let v = CLongLong(value.value.value)
    return Triple(a: v, b: v &+ CLongLong(k), c: v &* CLongLong(k))
  }
}

// Virtual methods.
extension Ref<Cell<Shape>> {
  @cxx @implementation
  func area() -> CInt { value.value.sides }
}

extension Ref<MutableCell<Shape>> {
  @cxx @implementation
  func grow(_ by: CInt) { value.value.sides &+= by }
}

// A class with a copy constructor.
extension Ref<MutableCell<Tracked>> {
  @cxx @implementation
  func touch() { unsafe value.unsafeBorrow.value &+= 1 }
}

// A struct of a namespace, through a type alias.
typealias PointRef = Ref<MutableCell<geometry.Point>>

extension PointRef {
  @cxx @implementation
  func moveBy(_ dx: CInt) { value.value.x &+= dx }
}

// Swift calls the imported declaration; the implementation is not visible.
@cxx @implementation
func callBump(_ counter: Ref<MutableCell<Counter>>, _ by: CInt) -> CInt {
  counter.absorbTwice(Ref(by).cell()) // expected-error{{'absorbTwice' is inaccessible due to 'internal' protection level}}
  var copy = counter.value.value
  copy.bump(by)
  return copy.count
}


// Rejected.

extension Ref<MutableCell<Rejections>> {
  // Only an instance method takes the cell as `self`.
  // expected-error@+2{{'@cxx' can only be applied to global functions or functions in extensions of C++ namespaces, structs, and classes}}
  // expected-error@+1{{could not find imported function 'make' matching static method 'make()'; make sure you import the module or header that declares it}}
  @cxx @implementation
  static func make() -> CInt { 0 }

  // The `Ref` is `this`; it is not reassigned.
  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'mutating'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx @implementation
  mutating func mutated() {}

  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'borrowing'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx @implementation
  borrowing func borrowed() {}

  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'consuming'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx @implementation
  consuming func consumed() {}

  // The kind of cell is the constness of the method.
  // expected-error@+2{{instance method 'constInMutableCell()' should be declared in an extension of a 'Ref' of a 'Cell' to match 'const' instance method declared by the header}}
  @cxx @implementation
  func constInMutableCell() {}

  // expected-error@+1{{could not find imported function 'notDeclared' matching instance method 'notDeclared()'; make sure you import the module or header that declares it}}
  @cxx @implementation
  func notDeclared() {}

  // Two implementations of one method.
  @cxx @implementation
  func twice() {} // expected-note{{previously implemented here}}

  // expected-error@+1{{duplicate implementation of imported instance method 'twice()'}}
  @cxx(twice) @implementation
  func twiceAgain() {}

  @cxx @implementation
  func both() {} // expected-note{{previously implemented here}}
}

extension Rejections {
  // expected-error@+1{{duplicate implementation of imported instance method 'both()'}}
  @unsafe @cxx @implementation
  mutating func both() {}
}

extension Ref<Cell<Rejections>> {
  // expected-error@+2{{instance method 'nonConstInCell()' should be declared in an extension of a 'Ref' of a 'MutableCell' to match non-'const' instance method declared by the header}}
  @cxx @implementation
  func nonConstInCell() {}
}

// A `Ref` of the struct assumes that nothing else writes it.
extension Ref<Rejections> {
  // expected-error@+2{{'@cxx' can only be applied to global functions or functions in extensions of C++ namespaces, structs, and classes}}
  // expected-error@+1{{could not find imported function 'inCell' matching instance method 'inCell()'; make sure you import the module or header that declares it}}
  @cxx @implementation
  func inCell() {}
}

// The cell itself is not `this`.
extension MutableCell<Rejections> {
  // expected-error@+2{{'@cxx' can only be applied to global functions or functions in extensions of C++ namespaces, structs, and classes}}
  // expected-error@+1{{could not find imported function 'inCell' matching instance method 'inCell()'; make sure you import the module or header that declares it}}
  @cxx @implementation
  func inCell() {}
}

// The `self` of a foreign reference type is the object.
extension Ref<MutableCell<Node>> {
  // expected-error@+2{{'@cxx' can only be applied to global functions or functions in extensions of C++ namespaces, structs, and classes}}
  // expected-error@+1{{could not find imported function 'visit' matching instance method 'visit()'; make sure you import the module or header that declares it}}
  @cxx @implementation
  func visit() {}
}
