// A safe `@cxx @implementation` function must have the signature derived
// from the C++ declaration.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}functions.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Functions


// A counted pointer that does not escape is a span of cells, without a count.

@cxx @implementation
func sumSpan(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func fillSpan(_ p: Span<MutableCell<CInt>>, _ value: CInt) {}


// A `restrict` pointer that does not escape is a plain span, which is `inout`
// if it is mutable.

@cxx @implementation
func sumRestrict(_ p: Span<CInt>) -> CInt { 0 }

@cxx @implementation
func fillRestrict(_ p: inout MutableSpan<CInt>, _ value: CInt) {}

@cxx @implementation
func sumRestrictBytes(_ p: RawSpan) -> CInt { 0 }

@cxx @implementation
func fillRestrictBytes(_ p: inout MutableRawSpan, _ value: CInt) {}


// A counted pointer that may escape is a buffer pointer, without a count.

@cxx @implementation
func findAny(
  _ p: UnsafeBufferPointer<CInt>, _ values: Span<Cell<CInt>>
) -> UnsafePointer<CInt>? { nil }

@cxx @implementation
func elementAfter(
  _ p: UnsafeMutableBufferPointer<CInt>, _ prefix: Span<Cell<CInt>>
) -> UnsafeMutablePointer<CInt> { fatalError() }

@cxx @implementation
func sumEscapingShared(
  _ p: UnsafeBufferPointer<CInt>, _ q: Span<Cell<CInt>>
) -> CInt { 0 }

@cxx @implementation
func sumEscapingBytes(
  _ p: UnsafeRawBufferPointer, _ q: Span<Cell<CInt>>
) -> CInt { 0 }

@cxx @implementation
func sumBuffer(_ p: UnsafeBufferPointer<CInt>) -> CInt { 0 }

@cxx @implementation
func sumRawBuffer(_ p: UnsafeRawBufferPointer) -> CInt { 0 }


// Nullability

@cxx @implementation
func sumNullable(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func sumUnspecified(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func sumOrNull(_ p: Span<Cell<CInt>>?) -> CInt { 0 }

@cxx @implementation
func sumOrNullUnspecified(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func fillOrNull(_ p: Span<MutableCell<CInt>>?, _ value: CInt) {}


// Counts

@cxx @implementation
func sumShared(
  _ p: Span<Cell<CInt>>, _ q: Span<Cell<CInt>>
) -> CInt { 0 }

@cxx @implementation
func sumScaled(
  _ p: Span<Cell<CInt>>, _ n: CInt, _ scale: CInt
) -> CInt { 0 }

@cxx @implementation
func sumFour(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func sumCast(_ p: Span<Cell<CInt>>, _ n: CInt) -> CInt { 0 }

@cxx @implementation
func sumCountFirst(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func sumLongCount(_ p: Span<Cell<CInt>>) -> CInt { 0 }


// The Swift name is free. The function is found by its C++ name.

@cxx(sumRenamed) @implementation
func sumRenamedImpl(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func sumLabeled(values p: Span<Cell<CInt>>, scale: CInt) -> CInt { 0 }


// Other parameters and the result

@cxx @implementation
func sumWithPair(_ p: Span<Cell<CInt>>, _ pair: Pair) -> CInt { 0 }

@cxx @implementation
func sumWithTracked(
  _ tracked: Tracked, _ p: Span<Cell<CInt>>
) -> CInt { 0 }

@cxx @implementation
func sumExternC(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// A pointer with another bounds annotation and a `lifetimebound` parameter
// stay as imported.

@cxx @implementation
func sumWithSingle(
  _ first: UnsafeMutablePointer<CInt>, _ p: Span<Cell<CInt>>
) -> CInt { 0 }

@cxx @implementation
func endedByAndSpan(
  _ start: UnsafePointer<CInt>, _ end: UnsafePointer<CInt>,
  _ p: Span<Cell<CInt>>
) -> CInt { 0 }

@cxx @implementation
func terminatedAndSpan(
  _ name: UnsafePointer<CChar>, _ p: Span<Cell<CInt>>
) -> CInt { 0 }

@cxx @implementation
func firstOrSpan(
  _ first: UnsafePointer<CInt>, _ p: Span<Cell<CInt>>
) -> UnsafePointer<CInt> { unsafe first }


// Access levels

@cxx @implementation
internal func sumInternal(_ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
private func sumPrivate(_ p: Span<Cell<CInt>>) -> CInt { 0 }


// A span of cells does not require `@unsafe`, but allows it.

@cxx @implementation
func sumWithNode(_ node: SafeNode, _ p: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func fillThenSum(
  _ p: Span<MutableCell<CInt>>, _ q: Span<Cell<CInt>>
) -> CInt { 0 }

@unsafe @cxx @implementation
func sumUnsafe(_ p: Span<Cell<CInt>>) -> CInt { 0 }


// Swift callers call the implementation, or the wrapper with a `Span`.

func callers(
  _ span: Span<CInt>, _ cells: Span<MutableCell<CInt>>,
  _ buffer: UnsafeBufferPointer<CInt>
) {
  _ = sumSpan(span.cells())
  _ = sumRenamedImpl(span.cells())
  _ = sumLabeled(values: span.cells(), scale: 2)
  fillSpan(cells, 0)
  _ = unsafe sumUnsafe(span.cells())
  _ = unsafe findAny(buffer, span.cells())
  _ = sumSpan(span)
}


// The number of parameters must be the derived one.

// expected-error@+2{{global function 'mismatchCountKept' cannot implement C++ function 'mismatchCountKept' because it must have 1 parameter}}
@cxx @implementation
func mismatchCountKept(_ p: Span<Cell<CInt>>, _ n: CInt) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchCountDropped' cannot implement C++ function 'mismatchCountDropped' because it must have 3 parameters}}
@cxx @implementation
func mismatchCountDropped(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// A pointer that may escape is not passed with its count.

// expected-error@+2{{global function 'mismatchBuffer' cannot implement C++ function 'mismatchBuffer' because it must have 2 parameters}}
@cxx @implementation
func mismatchBuffer(
  _ p: UnsafePointer<CInt>, _ n: CInt, _ q: Span<Cell<CInt>>
) -> CInt { 0 }

// So must the type of each parameter.

// expected-error@+2{{global function 'mismatchKind' cannot implement C++ function 'mismatchKind' because parameter 'p' must have type 'Span<Cell<CInt>>'}}{{24-49=Span<Cell<CInt>>}}
@cxx @implementation
func mismatchKind(_ p: UnsafeBufferPointer<CInt>) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchElement' cannot implement C++ function 'mismatchElement' because parameter 'p' must have type 'Span<Cell<CInt>>'}}{{27-48=Span<Cell<CInt>>}}
@cxx @implementation
func mismatchElement(_ p: Span<Cell<CLongLong>>) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchMutability' cannot implement C++ function 'mismatchMutability' because parameter 'p' must have type 'Span<MutableCell<CInt>>'}}{{30-46=Span<MutableCell<CInt>>}}
@cxx @implementation
func mismatchMutability(_ p: Span<Cell<CInt>>) {}

// expected-error@+2{{global function 'mismatchConstness' cannot implement C++ function 'mismatchConstness' because parameter 'p' must have type 'Span<Cell<CInt>>'}}{{29-52=Span<Cell<CInt>>}}
@cxx @implementation
func mismatchConstness(_ p: Span<MutableCell<CInt>>) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchOptional' cannot implement C++ function 'mismatchOptional' because parameter 'p' must have type 'Span<Cell<CInt>>'}}{{28-45=Span<Cell<CInt>>}}
@cxx @implementation
func mismatchOptional(_ p: Span<Cell<CInt>>?) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchNotOptional' cannot implement C++ function 'mismatchNotOptional' because parameter 'p' must have type 'Span<Cell<CInt>>?'}}{{31-47=Span<Cell<CInt>>?}}
@cxx @implementation
func mismatchNotOptional(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchOther' cannot implement C++ function 'mismatchOther' because parameter 'flag' must have type 'CBool'}}{{51-55=CBool}}
@cxx @implementation
func mismatchOther(_ p: Span<Cell<CInt>>, _ flag: CInt) -> CInt { 0 }

// A pointer that may escape is not a span.

// expected-error@+2{{global function 'mismatchEscaping' cannot implement C++ function 'mismatchEscaping' because parameter 'p' must have type 'UnsafeBufferPointer<CInt>'}}{{28-44=UnsafeBufferPointer<CInt>}}
@cxx @implementation
func mismatchEscaping(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// A span whose elements are not cells is a mismatch, unless the pointer is
// `restrict`.

// expected-error@+2{{global function 'mismatchSpan' cannot implement C++ function 'mismatchSpan' because parameter 'p' must have type 'Span<Cell<CInt>>'}}{{24-34=Span<Cell<CInt>>}}
@cxx @implementation
func mismatchSpan(_ p: Span<CInt>) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchMutableSpan' cannot implement C++ function 'mismatchMutableSpan' because parameter 'p' must have type 'Span<MutableCell<CInt>>'}}{{31-54=Span<MutableCell<CInt>>}}
@cxx @implementation
func mismatchMutableSpan(_ p: inout MutableSpan<CInt>) {}

// For a `restrict` pointer the span of cells is the mismatch.

// expected-error@+2{{global function 'mismatchRestrict' cannot implement C++ function 'mismatchRestrict' because parameter 'p' must have type 'Span<CInt>'}}{{28-44=Span<CInt>}}
@cxx @implementation
func mismatchRestrict(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// So must its ownership. Only a mutable span has a specifier.

// expected-error@+2{{global function 'mismatchRestrictOwnership' cannot implement C++ function 'mismatchRestrictOwnership' because parameter 'p' must be 'inout'}}{{37-46=inout}}
@cxx @implementation
func mismatchRestrictOwnership(_ p: borrowing MutableSpan<CInt>) {}

// expected-error@+2{{global function 'mismatchInout' cannot implement C++ function 'mismatchInout' because parameter 'p' must not be 'inout'}}{{25-31=}}
@cxx @implementation
func mismatchInout(_ p: inout Span<Cell<CInt>>) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchBorrowing' cannot implement C++ function 'mismatchBorrowing' because parameter 'p' must not be 'borrowing'}}{{29-39=}}
@cxx @implementation
func mismatchBorrowing(_ p: borrowing Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func mismatchOtherInout(
  _ p: Span<Cell<CInt>>,
  _ value: inout CInt // expected-error{{global function 'mismatchOtherInout' cannot implement C++ function 'mismatchOtherInout' because parameter 'value' must not be 'inout'}}{{12-18=}}
) -> CInt { 0 }

// The result must be the imported one.

// expected-error@+2{{global function 'mismatchResult' cannot implement C++ function 'mismatchResult' because its result type must be 'CInt'}}
@cxx @implementation
func mismatchResult(_ p: Span<Cell<CInt>>) -> CLongLong { 0 }

// Every mismatch is reported.

// expected-error@+2{{global function 'mismatchSeveral' cannot implement C++ function 'mismatchSeveral' because its result type must be 'Void'}}
@cxx @implementation
func mismatchSeveral(
  _ p: UnsafeBufferPointer<CInt>, // expected-error{{global function 'mismatchSeveral' cannot implement C++ function 'mismatchSeveral' because parameter 'p' must have type 'Span<Cell<CInt>>'}}{{8-33=Span<Cell<CInt>>}}
  _ q: borrowing Span<MutableCell<CInt>> // expected-error{{global function 'mismatchSeveral' cannot implement C++ function 'mismatchSeveral' because parameter 'q' must not be 'borrowing'}}{{8-18=}}
) -> CInt { 0 }


// A safe-interop result is not supported.

// expected-error@+2{{safe-interop '@implementation' of global function 'resultCounted' does not yet support a safe-interop result type 'UnsafeBufferPointer<CInt>'}}
@cxx @implementation
func resultCounted(
  _ p: Span<Cell<CInt>>
) -> UnsafeBufferPointer<CInt> { fatalError() }


// No safe-interop signature without an annotation or with an unsupported one.

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'plainPointer' to a C++ signature}}
@cxx @implementation
func plainPointer(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'sizedInts' to a C++ signature}}
@cxx @implementation
func sizedInts(_ p: RawSpan) -> CInt { 0 }

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'unsupportedCount' to a C++ signature}}
@cxx @implementation
func unsupportedCount(_ p: Span<Cell<CInt>>, _ n: CInt) -> CInt { 0 }

// No safe-interop signature for a sized pointer that does not escape, unless
// it is `restrict`.

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'sumBytes' to a C++ signature}}
@cxx @implementation
func sumBytes(_ p: RawSpan) -> CInt { 0 }

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'fillBytes' to a C++ signature}}
@cxx @implementation
func fillBytes(_ p: inout MutableRawSpan, _ value: CInt) {}

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'sumBytesAndSpan' to a C++ signature}}
@cxx @implementation
func sumBytesAndSpan(
  _ p: UnsafeRawPointer, _ n: CInt, _ q: Span<Cell<CInt>>
) -> CInt { 0 }

// No safe-interop signature for a counted pointer that cannot be transformed,
// next to one that can.

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'sumIndirectAndSpan' to a C++ signature}}
@cxx @implementation
func sumIndirectAndSpan(
  _ p: UnsafePointer<CInt>, _ n: UnsafeMutablePointer<CInt>,
  _ q: Span<Cell<CInt>>
) -> CInt { 0 }

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'sumEscapingIndirect' to a C++ signature}}
@cxx @implementation
func sumEscapingIndirect(
  _ p: UnsafePointer<CInt>, _ n: UnsafeMutablePointer<CInt>,
  _ q: Span<Cell<CInt>>
) -> CInt { 0 }

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'sizedIntsAndSpan' to a C++ signature}}
@cxx @implementation
func sizedIntsAndSpan(
  _ p: UnsafePointer<CInt>, _ n: CInt, _ q: Span<Cell<CInt>>
) -> CInt { 0 }

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'incompleteAndSpan' to a C++ signature}}
@cxx @implementation
func incompleteAndSpan(
  _ p: OpaquePointer, _ n: CInt, _ q: Span<Cell<CInt>>
) -> CInt { 0 }

// No safe-interop signature for a result with a count.

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'resultPointer' to a C++ signature}}
@cxx @implementation
func resultPointer(
  _ p: Span<Cell<CInt>>
) -> UnsafePointer<CInt> { fatalError() }

// No safe-interop signature for a result that is not escapable.

// expected-error@+2{{cannot lower safe-interop '@implementation' of global function 'viewOf' to a C++ signature}}
// expected-error@+4{{a function cannot return a non-'Escapable' result}}
@cxx @implementation
func viewOf(
  _ src: UnsafePointer<CInt>, _ p: Span<Cell<CInt>>
) -> View { fatalError() }


// The generated entry point has to name every parameter.

// expected-error@+2{{cannot generate a C++ entry point for safe-interop '@implementation' of global function 'unnamedParameter'}}
@cxx @implementation
func unnamedParameter(_ p: Span<Cell<CInt>>, _ x: CInt) -> CInt { 0 }


// Members of C++ namespaces and types are not supported yet.

extension SafeNS {
  // expected-error@+1{{safe-interop '@implementation' of static method 'sumInNamespace' does not support members of C++ types and namespaces yet}}
  @cxx @implementation
  static func sumInNamespace(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

extension SafeRecord {
  // expected-error@+1{{safe-interop '@implementation' of static method 'sumStatic' does not support members of C++ types and namespaces yet}}
  @cxx @implementation
  static func sumStatic(_ p: Span<Cell<CInt>>) -> CInt { 0 }

  // expected-error@+1{{safe-interop '@implementation' of instance method 'sumMethod' does not support members of C++ types and namespaces yet}}
  @cxx @implementation
  func sumMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

// Nor is a method implemented in an extension of a `Ref` of a cell.

@available(SwiftStdlib 6.2, *)
extension Ref<Cell<SafeRecord>> {
  // expected-error@+1{{safe-interop '@implementation' of instance method 'sumCellMethod' does not support members of C++ types and namespaces yet}}
  @cxx @implementation
  func sumCellMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}

struct NotImported {}

extension NotImported {
  // expected-error@+1{{'@cxx' can only be applied to global functions or functions in extensions of C++ namespaces, structs, and classes}}
  @cxx @implementation
  func sumMethod(_ p: Span<Cell<CInt>>) -> CInt { 0 }
}


// Neither are C++ reference parameters.

// expected-error@+2{{safe-interop '@implementation' of global function 'fillFromReference' does not support C++ reference parameters yet}}
@cxx @implementation
func fillFromReference(_ p: Span<MutableCell<CInt>>, _ value: borrowing CInt) {}

// expected-error@+2{{safe-interop '@implementation' of global function 'countInto' does not support C++ reference parameters yet}}
@cxx @implementation
func countInto(_ p: Span<Cell<CInt>>, _ counter: inout CInt) -> CInt { 0 }

// expected-error@+2{{global function 'sumRValue' cannot implement C++ function 'sumRValue' because rvalue reference parameters and return types are not yet supported}}
@cxx @implementation
func sumRValue(_ p: Span<Cell<CInt>>, _ x: consuming CInt) -> CInt { 0 }


// The rules of any `@cxx` implementation apply to a safe one.

// expected-error@+2{{global function 'sumDefined' cannot implement C++ function 'sumDefined' because it already has a definition}}
@cxx @implementation
func sumDefined(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// expected-error@+2{{global function 'sumInline' cannot implement C++ function 'sumInline' because it is declared 'inline'}}
@cxx @implementation
func sumInline(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// Whatever the implementation's signature.
// expected-error@+2{{global function 'sumInlineMismatched' cannot implement C++ function 'sumInlineMismatched' because it is declared 'inline'}}
@cxx @implementation
func sumInlineMismatched(_ p: Span<CInt>) -> CInt { 0 }

@cxx @implementation
func sumWithTrackedBorrowing(
  _ tracked: borrowing Tracked, // expected-error{{global function 'sumWithTrackedBorrowing' cannot implement C++ function 'sumWithTrackedBorrowing' because parameter 'tracked' of non-trivial C++ class type is 'borrowing'}}
  _ p: Span<Cell<CInt>>
) -> CInt { 0 }

@cxx @implementation
func sumWithTrackedConsuming(
  _ tracked: consuming Tracked, // expected-error{{global function 'sumWithTrackedConsuming' cannot implement C++ function 'sumWithTrackedConsuming' because parameter 'tracked' of non-trivial C++ class type is 'consuming'}}
  _ p: Span<Cell<CInt>>
) -> CInt { 0 }

// expected-error@+2{{global function 'nodeUnretained' cannot implement C++ function 'nodeUnretained' because it returns a foreign reference type without a 'SWIFT_RETURNS_RETAINED' annotation, which is not yet supported}}
@cxx @implementation
func nodeUnretained(_ p: Span<Cell<CInt>>) -> SafeNode { fatalError() }

// expected-warning@+2{{symbol name 'swift_retain_n' is reserved for the Swift runtime}}
@cxx @implementation
func swift_retain_n(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// expected-error@+2{{global function 'sumUnavailable' does not match the declaration in the header because it must be unavailable in Swift}}
@cxx @implementation
func sumUnavailable(_ p: Span<Cell<CInt>>) -> CInt { 0 }


// A member of an overload set is not found yet.

// expected-error@+1{{could not find imported function 'sumOverloaded' matching global function 'sumOverloaded'}}
@cxx @implementation
func sumOverloaded(_ p: Span<Cell<CInt>>) -> CInt { 0 }


// A C++ entry point is neither `async` nor throwing.

// expected-error@+1{{'@cxx' global function cannot be asynchronous}}
@cxx @implementation
func sumAsync(_ p: Span<Cell<CInt>>) async -> CInt { 0 }

// expected-error@+1{{raising errors from '@cxx' functions is not supported}}
@cxx @implementation
func sumThrowing(_ p: Span<Cell<CInt>>) throws -> CInt { 0 }
