// A safe `@cxx @implementation` function may implement a member of a C++
// namespace.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}namespaces.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Namespaces


// Members of a namespace, one of them under another Swift name.

extension Outer {
  @cxx @implementation
  static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  static func fill(_ p: Span<MutableCell<CInt>>, _ value: CInt) {}

  @cxx @implementation
  static func stored(_ p: UnsafeBufferPointer<CInt>) -> CInt { 0 }

  @cxx(weighted) @implementation
  static func scale(values p: Span<Cell<CInt>>, by weight: CInt) -> CInt { 0 }
}


// Overloads, one of them implemented the ordinary way.

extension Outer {
  @cxx @implementation
  static func total(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  static func total(_ p: Span<Cell<CLongLong>>) -> CLongLong { 0 }

  @cxx @implementation
  static func total(_ x: CInt) -> CInt { 0 }
}


// A nested namespace, an inline namespace, and a namespace that is reopened.

extension Outer.Inner {
  @cxx @implementation
  static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

extension Outer {
  @cxx @implementation
  static func versioned(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  @cxx @implementation
  static func reopened(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A function of the same name at the top level is another function.

@cxx @implementation
func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }


// Swift callers reach the safe functions by their parameter types and the C++
// functions by their own.

func callers(_ span: Span<Cell<CInt>>, _ p: UnsafePointer<CInt>) -> CInt {
  let safe = Outer.sum(span) + Outer.Inner.sum(span) + sum(span) +
    Outer.scale(values: span, by: 2)
  let imported = unsafe Outer.sum(p, 1) + Outer.Inner.sum(p, 1) + sum(p, 1)
  return safe + imported
}

// The generated entry point of a member is not a top-level function.

func notAtTheTopLevel(_ p: UnsafePointer<CInt>) -> CInt {
  return unsafe reopened(p, 1) // expected-error{{cannot find 'reopened' in scope}}
}


// A member of a namespace is a static method.

extension Outer {
  // expected-error@+2{{instance method 'notStatic' does not match static method declared in header}}{{3-3=static }}
  @cxx @implementation
  func notStatic(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// The rules of a safe implementation at the top level apply.

extension Outer {
  // expected-error@+2{{static method 'mismatched' cannot implement C++ function 'mismatched' because parameter 'p' must have type 'Span<Cell<CInt>>'}}{{31-41=Span<Cell<CInt>>}}
  @cxx @implementation
  static func mismatched(_ p: Span<CInt>) -> CInt { 0 }

  // expected-error@+1{{cannot lower safe-interop '@implementation' of static method 'plain' to a C++ signature}}
  @cxx @implementation
  static func plain(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+2{{static method 'alreadyDefined' cannot implement C++ function 'alreadyDefined' because it already has a definition}}
  @cxx @implementation
  static func alreadyDefined(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+1{{static method 'sameSignature' could implement any of several imported overloads of 'sameSignature' that have the same safe-interop signature}}
  @cxx @implementation
  static func sameSignature(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A function is looked up in the namespace that is extended.

extension Outer {
  // expected-error@+1{{could not find imported function 'onlyInner' matching static method 'onlyInner'}}
  @cxx @implementation
  static func onlyInner(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// A member is implemented once.

extension Outer {
  @cxx @implementation
  static func twice(_ p: Span<Cell<CInt>>) -> CInt { 0 } // expected-note{{previously implemented here}}

  // expected-error@+1{{duplicate implementation of imported static method 'twice'}}{{15-30=}}
  @cxx(twice) @implementation
  static func twiceAgain(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}
