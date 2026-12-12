// A safe `@cxx @implementation` function may implement a static method of a
// C++ class.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}methods.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Methods


// Static methods, one of them under another Swift name.

extension Stats {
  @cxx @implementation
  static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  static func fill(_ p: Span<MutableCell<CInt>>, _ value: CInt) {}

  @cxx @implementation
  static func stored(_ p: UnsafeBufferPointer<CInt>) -> CInt { 0 }

  @cxx(weighted) @implementation
  static func scale(values p: Span<Cell<CInt>>, by weight: CInt) -> CInt { 0 }

  @cxx @implementation
  static func biased(_ p: Span<Cell<CInt>>, _ stats: Stats) -> CInt { 0 }
}


// Overloads, one of them implemented the ordinary way.

extension Stats {
  @cxx @implementation
  static func total(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  static func total(_ p: Span<Cell<CLongLong>>) -> CLongLong { 0 }

  @cxx @implementation
  static func total(_ x: CInt) -> CInt { 0 }
}


// A nested class, a class that is not trivially copyable, with a private
// method, and a foreign reference type.

extension Stats.Nested {
  @cxx @implementation
  static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

extension Tracked {
  @cxx @implementation
  static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  static func hidden(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

extension Node {
  @cxx @implementation
  static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// The access level may be the extension's, here of a class in a namespace
// and of a derived class.

public extension Geometry.Shape {
  @cxx @implementation
  static func area(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

private extension Derived {
  @cxx @implementation
  static func own(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// Swift callers reach the safe functions by their parameter types and the C++
// functions by their own.

func callers(_ span: Span<Cell<CInt>>, _ p: UnsafePointer<CInt>) -> CInt {
  let safe = Stats.sum(span) + Stats.Nested.sum(span) +
    Stats.scale(values: span, by: 2)
  let imported = unsafe Stats.sum(p, 1) + Stats.Nested.sum(p, 1)
  return safe + imported
}


// Instance methods are not supported yet.

extension Stats {
  // expected-error@+2{{safe-interop '@implementation' of instance method 'sumMethod' does not support instance methods yet}}
  @unsafe @cxx @implementation
  func sumMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+2{{safe-interop '@implementation' of instance method 'fillMethod' does not support instance methods yet}}
  @unsafe @cxx @implementation
  mutating func fillMethod(_ p: Span<MutableCell<CInt>>) -> CInt { 0 }
}

extension Node {
  // expected-error@+2{{safe-interop '@implementation' of instance method 'sumMethod' does not support instance methods yet}}
  @cxx @implementation
  func sumMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

// Nor is one implemented in an extension of a `Ref` of a cell.

@available(SwiftStdlib 6.2, *)
extension Ref<Cell<Stats>> {
  // expected-error@+2{{safe-interop '@implementation' of instance method 'sumCellMethod' does not support instance methods yet}}
  @cxx @implementation
  func sumCellMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A static overload next to an instance overload.

extension Stats {
  @cxx @implementation
  static func mixed(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+2{{safe-interop '@implementation' of instance method 'mixed' does not support instance methods yet}}
  @unsafe @cxx @implementation
  func mixed(_ p: Span<Cell<CLongLong>>) -> CInt { 0 }
}


// A static method is implemented by a static method, an instance method by an
// instance method.

extension Stats {
  // expected-error@+2{{instance method 'notStatic' does not match static method declared in header}}{{3-3=static }}
  @cxx @implementation
  func notStatic(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+2{{static method 'notInstance' does not match instance method declared in header}}
  @cxx @implementation
  static func notInstance(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// The rules of a safe implementation at the top level apply.

extension Stats {
  // expected-error@+2{{static method 'mismatched' cannot implement C++ function 'mismatched' because its result type must be 'CInt'}}
  @cxx @implementation
  static func mismatched(_ p: Span<Cell<CInt>>) -> Int { 0 }

  // expected-error@+1{{cannot lower safe-interop '@implementation' of static method 'plain' to a C++ signature}}
  @cxx @implementation
  static func plain(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+2{{safe-interop '@implementation' of static method 'byReference' does not support C++ reference parameters yet}}
  @unsafe @cxx @implementation
  static func byReference(
    _ p: Span<Cell<CInt>>, _ widget: inout Widget
  ) -> CInt { 0 }
}


// A static method is looked up in the class that is extended.

extension Derived {
  // expected-error@+1{{could not find imported function 'inherited' matching static method 'inherited'}}
  @cxx @implementation
  static func inherited(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A method of a specialization of a class template has no safe-interop
// signature.

extension IntBox {
  // expected-error@+1{{cannot lower safe-interop '@implementation' of static method 'sum' to a C++ signature}}
  @cxx @implementation
  static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A method is implemented once.

extension Stats {
  @cxx @implementation
  static func twice(_ p: Span<Cell<CInt>>) -> CInt { 0 } // expected-note{{previously implemented here}}

  // expected-error@+1{{duplicate implementation of imported static method 'twice'}}{{15-30=}}
  @cxx(twice) @implementation
  static func twiceAgain(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// `@cxx` is rejected in an extension of a Swift type, as for any
// implementation.

struct NotImported {}

extension NotImported {
  // expected-error@+1{{'@cxx' can only be applied to global functions or functions in extensions of C++ namespaces, structs, and classes}}
  @cxx @implementation
  static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}
