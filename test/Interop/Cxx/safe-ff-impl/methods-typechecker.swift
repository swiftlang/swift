// A safe `@cxx @implementation` function may implement a static method or an
// instance method of a C++ class.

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

  @unsafe @cxx @implementation
  func sumMethod(_ p: Span<Cell<CInt>>) -> CInt { value }

  @unsafe @cxx @implementation
  mutating func fillMethod(_ p: Span<MutableCell<CInt>>) { value += 1 }

  @unsafe @cxx @implementation
  func hiddenMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }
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

  @unsafe @cxx @implementation
  func perimeter(_ p: Span<Cell<CInt>>) -> CInt { sides }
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


// A const method is implemented by a method that is not `mutating`, a method
// that is not const by a `mutating` one. Both are `@unsafe`, as C++ code may
// access `self` during the call.

extension Stats {
  @unsafe @cxx @implementation
  func sumMethod(_ p: Span<Cell<CInt>>) -> CInt { bias }

  @unsafe @cxx @implementation
  mutating func fillMethod(_ p: Span<MutableCell<CInt>>) { bias += 1 }

  @unsafe @cxx(weightedMethod) @implementation
  func scaleMethod(values p: Span<Cell<CInt>>, by weight: CInt) -> CInt { 0 }
}


// A pointer that may escape is a buffer pointer. A `restrict` pointer is a
// plain span, which is `inout` if it is mutable.

extension Stats {
  @unsafe @cxx @implementation
  func storedMethod(_ p: UnsafeBufferPointer<CInt>) -> CInt { bias }

  @unsafe @cxx @implementation
  mutating func refillMethod(_ p: inout MutableSpan<CInt>) { bias += 1 }
}


// A const and a non-const overload are told apart by `mutating`. Their
// parameters are the same, so their Swift names differ.

extension Stats {
  @unsafe @cxx @implementation
  func both(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @unsafe @cxx(both) @implementation
  mutating func bothInPlace(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// Overloaded instance methods, and a static overload next to an instance
// overload.

extension Stats {
  @unsafe @cxx @implementation
  func count(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @unsafe @cxx @implementation
  func count(_ p: Span<Cell<CLongLong>>) -> CInt { 0 }

  @cxx @implementation
  static func mixed(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @unsafe @cxx @implementation
  func mixed(_ p: Span<Cell<CLongLong>>) -> CInt { 0 }
}


// A method that is not virtual, of a class with virtual methods.

extension Sensor {
  @unsafe @cxx @implementation
  func average(_ p: Span<Cell<CInt>>) -> CInt { offset }
}


// Swift callers reach the safe methods, which are `@unsafe`, and the C++
// methods.

func methodCallers(_ span: Span<Cell<CInt>>, _ p: UnsafePointer<CInt>) -> CInt {
  var stats = Stats()
  let safe = unsafe stats.sumMethod(span) + stats.both(span) +
    stats.bothInPlace(span) + stats.scaleMethod(values: span, by: 2)
  let imported = unsafe stats.sumMethod(p, 1) + stats.bothMutating(p, 1)
  return safe + imported
}


// An instance method should be `@unsafe`. Without it, only a warning, and none
// for the generated entry point.

extension Stats {
  // expected-warning@+3{{instance method 'unmarkedConst' should be marked '@unsafe' to implement C++ function 'unmarkedConst'}}{{-1:3-3=@unsafe }}
  // expected-note@+2{{C++ code may modify 'self' through another reference during the call}}
  @cxx @implementation
  func unmarkedConst(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-warning@+3{{instance method 'unmarkedNonConst' should be marked '@unsafe' to implement C++ function 'unmarkedNonConst'}}{{-1:3-3=@unsafe }}
  // expected-note@+2{{C++ code may violate exclusive access to 'self' during the call}}
  @cxx @implementation
  mutating func unmarkedNonConst(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// `mutating` agrees with `const`.

extension Stats {
  // expected-error@+2{{instance method 'constMethod' should not be 'mutating' to match 'const' instance method declared by the header}}
  @unsafe @cxx @implementation
  mutating func constMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+2{{instance method 'nonConstMethod' should be 'mutating' to match non-'const' instance method declared by the header}}
  @unsafe @cxx @implementation
  func nonConstMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// `self` has default ownership.

extension Stats {
  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'borrowing'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @unsafe @cxx @implementation
  borrowing func borrowed(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'consuming'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @unsafe @cxx @implementation
  consuming func consumed(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// Virtual methods are not supported yet, and a pure virtual method cannot be
// implemented.

extension Sensor {
  // expected-error@+2{{safe-interop '@implementation' of instance method 'read' does not support virtual methods yet}}
  @unsafe @cxx @implementation
  func read(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

extension Thermometer {
  // expected-error@+2{{safe-interop '@implementation' of instance method 'read' does not support virtual methods yet}}
  @unsafe @cxx @implementation
  func read(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

// expected-warning@+1{{'Abstract' is deprecated: abstract C++ classes cannot be used as values in Swift}}
extension Abstract {
  // expected-error@+2{{instance method 'pureMethod' cannot implement pure virtual C++ method 'pureMethod'}}
  @unsafe @cxx @implementation
  func pureMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// Instance methods of a foreign reference type are not supported yet.

extension Node {
  // expected-error@+2{{safe-interop '@implementation' of instance method 'sumMethod' does not support instance methods of foreign reference types yet}}
  @cxx @implementation
  func sumMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// Neither is a method implemented in an extension of a `Ref` of a cell.

@available(SwiftStdlib 6.2, *)
extension Ref<Cell<Stats>> {
  // expected-error@+2{{cannot generate a C++ entry point for safe-interop '@implementation' of instance method 'sumCellMethod'}}
  @cxx @implementation
  func sumCellMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }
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

  // expected-error@+2{{instance method 'mismatchedMutating' cannot implement C++ function 'mismatchedMutating' because it must have 1 parameter}}
  @unsafe @cxx @implementation
  mutating func mismatchedMutating(
    _ p: Span<MutableCell<CInt>>, _ n: CInt
  ) {}

  // expected-error@+2{{instance method 'mismatchedRestrict' cannot implement C++ function 'mismatchedRestrict' because parameter 'p' must have type 'Span<CInt>'}}{{32-48=Span<CInt>}}
  @unsafe @cxx @implementation
  func mismatchedRestrict(_ p: Span<Cell<CInt>>) -> CInt { 0 }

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
