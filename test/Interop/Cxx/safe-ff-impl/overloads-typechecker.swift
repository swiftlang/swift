// A safe `@cxx @implementation` function implements the overload whose
// safe-interop signature has its parameters.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}overloads.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Overloads


// By element type and by arity, next to an ordinary implementation.

@cxx @implementation
func total(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func total(_ p: Span<Cell<CLongLong>>) -> CLongLong { 0 }

@cxx @implementation
func total(_ p: Span<Cell<CInt>>, _ scale: CInt) -> CInt { 0 }

@cxx @implementation
func total(_ x: CInt) -> CInt { 0 }


// By the constness of the pointee.

@cxx @implementation
func touch(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func touch(_ p: Span<MutableCell<CInt>>) -> CInt { 0 }


// By a parameter that is not transformed.

@cxx @implementation
func scaled(_ p: Span<Cell<CInt>>, _ factor: CInt) -> CInt { 0 }

@cxx @implementation
func scaled(_ p: Span<Cell<CInt>>, _ factor: Double) -> Double { 0 }


// By the element type of a buffer pointer, and of a `restrict` pointer.

@cxx @implementation
func stored(_ p: UnsafeBufferPointer<CInt>) -> CInt { 0 }

@cxx @implementation
func stored(_ p: UnsafeBufferPointer<CLongLong>) -> CInt { 0 }

@cxx @implementation
func refill(_ p: inout MutableSpan<CInt>) {}

@cxx @implementation
func refill(_ p: inout MutableSpan<CLongLong>) {}


// The Swift name is free.

@cxx(count) @implementation
func countInts(in p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx(count) @implementation
func countLongs(in p: Span<Cell<CLongLong>>) -> CInt { 0 }


// An overload with a safe signature may be implemented the ordinary way, or
// not at all.

@cxx @implementation
func partial(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func partial(_ p: UnsafePointer<CLongLong>, _ n: CInt) -> CInt { 0 }


// A function template among the overloads.

@cxx @implementation
func generic(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func generic(_ p: Span<Cell<CLongLong>>) -> CInt { 0 }


// No overload has a safe-interop signature with these parameters.

// expected-error@+1{{could not find imported function 'unmatched' matching global function 'unmatched'}}
@cxx @implementation
func unmatched(_ p: Span<Cell<Float>>) -> CInt { 0 }

// expected-error@+1{{could not find imported function 'unmatched' matching global function 'unmatched'}}
@cxx @implementation
func unmatched(_ p: Span<Cell<CInt>>, _ n: CInt) -> CInt { 0 }

// expected-error@+1{{could not find imported function 'unmatched' matching global function 'unmatchedSpan'}}
@cxx(unmatched) @implementation
func unmatchedSpan(_ p: Span<CInt>) -> CInt { 0 }

// expected-error@+1{{could not find imported function 'plainOverloads' matching global function 'plainOverloads'}}
@cxx @implementation
func plainOverloads(_ p: Span<Cell<CInt>>) -> CInt { 0 }


// The parameter types select the overload. Its other rules follow.

// expected-error@+2{{global function 'mismatched' cannot implement C++ function 'mismatched' because its result type must be 'CInt'}}
@cxx @implementation
func mismatched(_ p: Span<Cell<CInt>>) -> CLongLong { 0 }

// expected-error@+2{{global function 'mismatched' cannot implement C++ function 'mismatched' because parameter 'p' must not be 'inout'}}{{22-28=}}
@cxx @implementation
func mismatched(_ p: inout Span<Cell<CLongLong>>) -> CInt { 0 }

// expected-error@+2{{global function 'mismatched' cannot implement C++ function 'mismatched' because parameter 'p' must not be 'consuming'}}{{22-32=}}
@cxx @implementation
func mismatched(_ p: consuming Span<Cell<Double>>) -> CInt { 0 }

// expected-error@+2{{global function 'wrongSpecifier' cannot implement C++ function 'wrongSpecifier' because parameter 'p' must be 'inout'}}{{26-35=inout}}
@cxx @implementation
func wrongSpecifier(_ p: borrowing MutableSpan<CInt>) {}


// Two overloads have the same safe-interop signature.

// expected-error@+1{{global function 'sameSignature' could implement any of several imported overloads of 'sameSignature' that have the same safe-interop signature}}
@cxx @implementation
func sameSignature(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func sameSignature(_ p: Span<Cell<CLongLong>>) -> CInt { 0 }


// An overload is implemented once, safely or not.

@cxx @implementation
func twice(_ p: Span<Cell<CInt>>) -> CInt { 0 } // expected-note{{previously implemented here}}

// expected-error@+1{{duplicate implementation of imported global function 'twice'}}{{6-21=}}
@cxx @implementation
func twice(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt { 0 }

@cxx @implementation
func twice(_ p: UnsafePointer<CLongLong>, _ n: CInt) -> CInt { 0 } // expected-note{{previously implemented here}}

// expected-error@+1{{duplicate implementation of imported global function 'twice'}}{{6-21=}}
@cxx @implementation
func twice(_ p: Span<Cell<CLongLong>>) -> CInt { 0 }

@cxx @implementation
func twice(_ p: Span<Cell<Float>>) -> CInt { 0 } // expected-note{{previously implemented here}}

// expected-error@+1{{duplicate implementation of imported global function 'twice'}}{{13-28=}}
@cxx(twice) @implementation
func twiceAgain(_ p: Span<Cell<Float>>) -> CInt { 0 }

@cxx @implementation
func twice(_ p: Span<Cell<Double>>) -> CInt { 0 }


// `inout` selects the overload that takes a C++ reference.

// expected-error@+2{{safe-interop '@implementation' of global function 'byReference' does not support C++ reference parameters yet}}
@unsafe @cxx @implementation
func byReference(_ p: Span<Cell<CInt>>, _ w: inout Widget) -> CInt { 0 }

// expected-error@+2{{safe-interop '@implementation' of global function 'byConstReference' does not support C++ reference parameters yet}}
@unsafe @cxx(byReference) @implementation
func byConstReference(_ p: Span<Cell<CInt>>, _ w: borrowing Widget) -> CInt { 0 }


// An overload that is defined cannot be implemented.

// expected-error@+2{{global function 'alreadyDefined' cannot implement C++ function 'alreadyDefined' because it already has a definition}}
@cxx @implementation
func alreadyDefined(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func alreadyDefined(_ p: Span<Cell<CLongLong>>) -> CInt { 0 }
