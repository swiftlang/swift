// A safe `@cxx @implementation` function spells a C++ reference parameter as
// any `@cxx` implementation does, `borrowing` for a const reference, `inout`
// for any other, and `@unsafe` on the function.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}references.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import References


// A const reference is `borrowing`, a reference that is not const `inout`.

@unsafe @cxx @implementation
func fillFrom(_ p: Span<MutableCell<CInt>>, _ value: borrowing CInt) {}

@unsafe @cxx @implementation
func countInto(_ p: Span<Cell<CInt>>, _ counter: inout CInt) {}


// A reference next to a pointer that may escape, which is a buffer pointer,
// and next to a `restrict` pointer, which is a plain span.

@unsafe @cxx @implementation
func storeInto(_ p: UnsafeMutableBufferPointer<CInt>, _ counter: inout CInt) {}

@unsafe @cxx @implementation
func refillFrom(_ p: inout MutableSpan<CInt>, _ value: borrowing CInt) {}


// A class behind the reference, also one that is not trivially copyable.

@unsafe @cxx @implementation
func sumWith(_ p: Span<Cell<CInt>>, _ pair: borrowing Pair) -> CInt { 0 }

@unsafe @cxx @implementation
func minMax(_ p: Span<Cell<CInt>>, _ result: inout Pair) {}

@unsafe @cxx @implementation
func sumTracked(_ p: Span<Cell<CInt>>, _ tracked: borrowing Tracked) -> CInt {
  0
}

@unsafe @cxx @implementation
func storeTracked(_ p: Span<Cell<CInt>>, _ tracked: inout Tracked) {}


// A reference to a foreign reference type is the object, and needs no
// `@unsafe`.

@cxx @implementation
func sumNode(_ p: Span<Cell<CInt>>, _ node: borrowing Node) -> CInt { 0 }

@cxx @implementation
func storeNode(_ p: Span<Cell<CInt>>, _ node: Node) {}


// A pointer behind the reference.

@unsafe @cxx @implementation
func firstAfter(
  _ p: Span<Cell<CInt>>, _ cursor: borrowing UnsafePointer<CInt>
) -> CInt { 0 }

@unsafe @cxx @implementation
func advance(_ p: Span<Cell<CInt>>, _ cursor: inout UnsafePointer<CInt>) {}


// Another Swift name and argument labels.

@unsafe @cxx(scaleInto) @implementation
func scale(
  _ p: Span<Cell<CInt>>, by factor: borrowing CInt, into result: inout CInt
) {}


// Members.

extension Maths {
  @unsafe @cxx @implementation
  static func sumInto(_ p: Span<Cell<CInt>>, _ result: inout CInt) {}
}

extension Accumulator {
  @unsafe @cxx @implementation
  static func reset(
    _ p: Span<Cell<CInt>>, _ accumulator: inout Accumulator
  ) {}

  @unsafe @cxx @implementation
  func scaled(_ p: Span<Cell<CInt>>, _ factor: borrowing CInt) -> CInt { 0 }

  @unsafe @cxx @implementation
  mutating func drain(_ p: Span<Cell<CInt>>, _ other: inout Accumulator) {}
}


// A const reference must be `borrowing`.

// expected-error@+2{{global function 'notBorrowing' cannot implement C++ function 'notBorrowing' because parameter 'value' must be 'borrowing' to match a C++ 'const' reference}}{{51-51=borrowing }}
@unsafe @cxx @implementation
func notBorrowing(_ p: Span<Cell<CInt>>, _ value: CInt) {}

// expected-error@+2{{global function 'constInOut' cannot implement C++ function 'constInOut' because parameter 'value' must be 'borrowing' to match a C++ 'const' reference}}{{49-54=borrowing}}
@unsafe @cxx @implementation
func constInOut(_ p: Span<Cell<CInt>>, _ value: inout CInt) {}


// A reference that is not const must be `inout`.

// expected-error@+2{{global function 'notInOut' cannot implement C++ function 'notInOut' because parameter 'counter' must be 'inout' to match a C++ reference}}{{49-49=inout }}
@unsafe @cxx @implementation
func notInOut(_ p: Span<Cell<CInt>>, _ counter: CInt) {}

// expected-error@+2{{global function 'borrowedInOut' cannot implement C++ function 'borrowedInOut' because parameter 'counter' must be 'inout' to match a C++ reference}}{{54-63=inout}}
@unsafe @cxx @implementation
func borrowedInOut(_ p: Span<Cell<CInt>>, _ counter: borrowing CInt) {}

extension Checked {
  // expected-error@+2{{instance method 'notInOut' cannot implement C++ function 'notInOut' because parameter 'counter' must be 'inout' to match a C++ reference}}{{51-51=inout }}
  @unsafe @cxx @implementation
  func notInOut(_ p: Span<Cell<CInt>>, _ counter: CInt) -> CInt { 0 }
}

// The object of a foreign reference type is not `inout`.

// expected-error@+2{{global function 'nodeInOut' cannot implement C++ function 'nodeInOut' because parameter 'node' must not be 'inout'}}{{47-53=}}
@cxx @implementation
func nodeInOut(_ p: Span<Cell<CInt>>, _ node: inout Node) {}

// The expected declaration spells each reference.

// expected-error@+2{{global function 'keptCount' cannot implement C++ function 'keptCount' because it must have 3 parameters}}
@unsafe @cxx @implementation
func keptCount(
  _ p: Span<Cell<CInt>>, _ n: CInt, _ value: borrowing CInt,
  _ counter: inout CInt
) {}


// A function that takes a reference must be `@unsafe`.

// expected-error@+2{{global function 'unmarked' must be marked '@unsafe' to implement C++ function 'unmarked'}}{{-1:1-1=@unsafe }}
@cxx @implementation
func unmarked(
  _ p: Span<Cell<CInt>>,
  _ value: borrowing CInt, // expected-note{{C++ callers may modify parameter 'value' through another reference during the call}}
  _ counter: inout CInt // expected-note{{C++ callers may violate exclusive access to 'inout' parameter 'counter'}}
) {}


// A count that is passed by reference has no safe signature.

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'countByReference' to a C++ signature}}
@unsafe @cxx @implementation
func countByReference(_ p: Span<Cell<CInt>>) -> CInt { 0 }


// A function with a lifetime dependence is not supported yet, since the
// generated entry point states none.

// expected-error@+2{{cannot generate a C++ entry point for safe-interop '@implementation' of global function 'captureView'}}
@unsafe @cxx @implementation
func captureView(_ out: inout View, _ source: View, _ p: Span<Cell<CInt>>) {}

// FIXME: A reference to a type that is not escapable depends on itself by
// default, which the entry point would match.

// expected-error@+2{{cannot generate a C++ entry point for safe-interop '@implementation' of global function 'fillView'}}
@unsafe @cxx @implementation
func fillView(_ out: inout View, _ p: Span<Cell<CInt>>) {}
