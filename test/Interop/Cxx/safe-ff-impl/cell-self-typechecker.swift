// A safe `@cxx @implementation` function may implement an instance method of
// a C++ value type in an extension of a `Ref` of a cell, which is its `self`.
// It needs no `@unsafe`.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}cell-self.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import CellSelf


// A const method is implemented in an extension of `Ref<Cell<T>>`, one that
// is not const in an extension of `Ref<MutableCell<T>>`.

extension Ref<Cell<Counter>> {
  @cxx @implementation
  func sum(_ p: Span<Cell<CInt>>) -> CInt {
    var sum = value.value.count
    for i in p.indices { sum &+= p[i].value }
    return sum
  }

  // The const overload of a pair.
  @cxx @implementation
  func which(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // Overloads, one of them implemented the ordinary way.
  @cxx @implementation
  func measure(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  func measure(_ p: Span<Cell<CLongLong>>) -> CInt { 0 }

  @cxx @implementation
  func measure(_ x: CInt) -> CInt { 0 }

  // The Swift name is free.
  @cxx(weighted) @implementation
  func scale(values p: Span<Cell<CInt>>, by weight: CInt) -> CInt { 0 }

  // A pointer that may escape is a buffer pointer.
  @cxx @implementation
  func stored(_ p: UnsafeBufferPointer<CInt>) -> CInt { 0 }
}

extension Ref<MutableCell<Counter>> {
  @cxx @implementation
  func fill(_ p: Span<MutableCell<CInt>>) {
    for i in p.indices { p[i].value = value.value.count }
    value.value.count &+= 1
  }

  // The non-const overload of a pair.
  @cxx @implementation
  func which(_ p: Span<Cell<CInt>>) -> CInt { 1 }

  // A `restrict` pointer is a plain span.
  @cxx @implementation
  func refill(_ p: inout MutableSpan<CInt>) {}
}


// A reference parameter is spelled as in any `@cxx` implementation, which
// must then be `@unsafe`.

extension Ref<Cell<Counter>> {
  @unsafe @cxx @implementation
  func sumInto(_ result: inout CInt, _ p: Span<Cell<CInt>>) {}
}


// One overload of a pair may be implemented in an extension of the struct.

extension Ref<Cell<Counter>> {
  @cxx @implementation
  func mixed(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

extension Counter {
  @unsafe @cxx @implementation
  mutating func mixed(_ p: Span<Cell<CInt>>) -> CInt { 1 }
}


// The extension may bind `Value` with a `where` clause, or extend a type
// alias.

extension Ref where Value == Cell<Tracked> {
  @cxx @implementation
  func sum(_ p: Span<Cell<CInt>>) -> CInt { unsafe value.unsafeBorrow.value }
}

typealias PointRef = Ref<MutableCell<Geometry.Point>>

extension PointRef {
  @cxx @implementation
  func moveBy(_ p: Span<Cell<CInt>>) { value.value.x &+= CInt(p.count) }
}


// Virtual methods, one of them under another Swift name, and a method that is
// not virtual.

extension Ref<Cell<Shape>> {
  @cxx @implementation
  func area(_ p: Span<Cell<CInt>>) -> CInt { value.value.sides } // expected-note{{'area' declared here}}

  @cxx @implementation
  func plain(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

extension Ref<MutableCell<Shape>> {
  @cxx(grow) @implementation
  func growImpl(_ p: Span<MutableCell<CInt>>) {} // expected-note{{'growImpl' declared here}}
}


// A Swift caller reaches a safe method through a `Ref` of a cell. On the
// struct it calls the imported method. It cannot name the implementation of
// a virtual method.

func callers(
  _ counter: Ref<Cell<Counter>>, _ mutableCounter: Ref<MutableCell<Counter>>,
  _ shape: Ref<Cell<Shape>>, _ mutableShape: Ref<MutableCell<Shape>>,
  _ cells: Span<Cell<CInt>>, _ mutableCells: Span<MutableCell<CInt>>,
  _ p: UnsafePointer<CInt>
) -> CInt {
  mutableCounter.fill(mutableCells)
  let safe = counter.sum(cells) + counter.which(cells) +
    mutableCounter.which(cells) + counter.scale(values: cells, by: 2)
  let imported = unsafe counter.value.value.sum(p, 1)

  // expected-error@+1{{'area' is inaccessible due to 'internal' protection level}}
  _ = shape.area(cells)
  // expected-error@+1{{'growImpl' is inaccessible due to 'internal' protection level}}
  mutableShape.growImpl(mutableCells)

  return safe + imported + shape.plain(cells)
}


// Rejected.

extension Ref<MutableCell<Rejections>> {
  // Only an instance method takes the cell as `self`.
  // expected-error@+1{{'@cxx' can only be applied to global functions or functions in extensions of C++ namespaces, structs, and classes}}
  @cxx @implementation
  static func make(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // The `Ref` is `this`. It is not reassigned.
  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'mutating'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx @implementation
  mutating func mutated(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // The kind of cell is the constness of the method.
  // expected-error@+2{{instance method 'constInMutableCell' should be declared in an extension of a 'Ref' of a 'Cell' to match 'const' instance method declared by the header}}
  @cxx @implementation
  func constInMutableCell(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // The signature that the note suggests is not `mutating`.
  // expected-error@+2{{instance method 'mismatchedCount' cannot implement C++ function 'mismatchedCount' because it must have 1 parameter}}
  @cxx @implementation
  func mismatchedCount(_ p: Span<MutableCell<CInt>>, _ n: CInt) {}

  // expected-error@+2{{instance method 'mismatchedResult' cannot implement C++ function 'mismatchedResult' because its result type must be 'CInt' (aka 'Int32')}}
  @cxx @implementation
  func mismatchedResult(_ p: Span<Cell<CInt>>) -> CLongLong { 0 }
}

extension Ref<Cell<Rejections>> {
  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'borrowing'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx @implementation
  borrowing func borrowed(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'consuming'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx @implementation
  consuming func consumed(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+2{{instance method 'nonConstInCell' should be declared in an extension of a 'Ref' of a 'MutableCell' to match non-'const' instance method declared by the header}}
  @cxx @implementation
  func nonConstInCell(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // A reference parameter still needs `@unsafe`.
  // expected-error@+2{{instance method 'unmarked' must be marked '@unsafe' to implement C++ function 'unmarked'}}{{-1:3-3=@unsafe }}
  @cxx @implementation
  func unmarked(
    _ result: inout CInt, // expected-note{{C++ callers may violate exclusive access to 'inout' parameter 'result'}}
    _ p: Span<Cell<CInt>>
  ) {}

  // expected-error@+2{{instance method 'mismatched' cannot implement C++ function 'mismatched' because parameter 'p' must have type 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}}{{24-34=Span<Cell<CInt>>}}
  @cxx @implementation
  func mismatched(_ p: Span<CInt>) -> CInt { 0 }

  // Two implementations of one method.
  @cxx @implementation
  func twice(_ p: Span<Cell<CInt>>) -> CInt { 0 } // expected-note{{previously implemented here}}

  // expected-error@+1{{duplicate implementation of imported instance method 'twice'}}
  @cxx(twice) @implementation
  func twiceAgain(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  func both(_ p: Span<Cell<CInt>>) -> CInt { 0 } // expected-note{{previously implemented here}}
}

extension Rejections {
  // expected-error@+1{{duplicate implementation of imported instance method 'both'}}
  @unsafe @cxx @implementation
  func both(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

// A `Ref` of the struct assumes that nothing else writes it.
extension Ref<Rejections> {
  // expected-error@+1{{'@cxx' can only be applied to global functions or functions in extensions of C++ namespaces, structs, and classes}}
  @cxx @implementation
  func inRef(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

// The `self` of a foreign reference type is the object.
extension Ref<Cell<Node>> {
  // expected-error@+1{{'@cxx' can only be applied to global functions or functions in extensions of C++ namespaces, structs, and classes}}
  @cxx @implementation
  func visit(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}
