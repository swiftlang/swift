// A safe `@cxx @implementation` function takes a `std::span` that does not
// escape as a span of cells.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -std=c++20 \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}std-span.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl
// REQUIRES: std_span

import StdSpan


// A span that does not escape has `Cell` for elements that are const and
// `MutableCell` for elements that are not.

@cxx @implementation
func sumSpan(_ s: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func fillSpan(_ s: Span<MutableCell<CInt>>, _ value: CInt) {}

@cxx(countSpan) @implementation
func numberOfElements(in s: Span<Cell<CInt>>) -> CInt { CInt(s.count) }


// Two spans, a span next to a counted pointer, and next to a reference.

@cxx @implementation
func copySpan(
  _ destination: Span<MutableCell<CInt>>, _ source: Span<Cell<CInt>>
) {}

@cxx @implementation
func dotProduct(_ a: Span<Cell<CInt>>, _ b: Span<Cell<CInt>>) -> CInt { 0 }

@unsafe @cxx @implementation
func sumInto(_ s: Span<Cell<CInt>>, _ result: inout CInt) {}


// A span next to a pointer that may escape, which is a buffer pointer, and
// next to a `restrict` pointer, which is a plain span.

@cxx @implementation
func sumStored(_ s: Span<Cell<CInt>>, _ p: UnsafeBufferPointer<CInt>) -> CInt {
  0
}

@cxx @implementation
func copyRestrict(_ s: Span<Cell<CInt>>, _ p: inout MutableSpan<CInt>) {}


// A span that may escape is not transformed.

@cxx @implementation
func sumKept(_ kept: ConstSpanOfInt, _ s: Span<Cell<CInt>>) -> CInt { 0 }


// The element is the imported one. A pointer is optional.

@cxx @implementation
func swapPairs(_ s: Span<MutableCell<Pair>>) {}

@cxx @implementation
func sumBoxes(_ s: Span<Cell<IntBox>>) -> CInt { 0 }

@cxx @implementation
func countNonNull(_ s: Span<Cell<UnsafePointer<CInt>?>>) -> CInt { 0 }


// A fixed extent.

@cxx @implementation
func sumFour(_ s: Span<Cell<CInt>>) -> CInt { 0 }

@cxx @implementation
func fillFour(_ s: Span<MutableCell<CInt>>) {}


// A type alias in a namespace, and one of an alias template.

extension Maths {
  @cxx @implementation
  static func sum(_ s: Span<Cell<CInt>>) -> CInt { 0 }
}

@cxx @implementation
func sumView(_ s: Span<Cell<CInt>>) -> CInt { 0 }


// Overloads are told apart by the kind of cell.

@cxx(pick) @implementation
func pickConst(_ s: Span<Cell<CInt>>) -> CInt { 0 }

@cxx(pick) @implementation
func pickMutable(_ s: Span<MutableCell<CInt>>) -> CInt { 1 }


// Methods of a value type, two of them in extensions of a `Ref` of a cell,
// and of a foreign reference type.

extension Accumulator {
  @cxx @implementation
  static func count(_ s: Span<Cell<CInt>>) -> CInt { 0 }

  @unsafe @cxx @implementation
  func sum(_ s: Span<Cell<CInt>>) -> CInt { total }

  @unsafe @cxx @implementation
  mutating func add(_ s: Span<Cell<CInt>>) {}
}

@available(SwiftStdlib 6.2, *)
extension Ref<Cell<Accumulator>> {
  @cxx @implementation
  func peak(_ s: Span<Cell<CInt>>) -> CInt { value.value.total }
}

@available(SwiftStdlib 6.2, *)
extension Ref<MutableCell<Accumulator>> {
  @cxx @implementation
  func clear(_ s: Span<MutableCell<CInt>>) {}
}

extension Shape {
  @cxx @implementation
  func area(_ s: Span<Cell<CInt>>) -> CInt { sides }

  @cxx @implementation
  func scaled(_ s: Span<Cell<CInt>>) -> CInt { sides }
}

extension Square {
  @cxx @implementation
  override func area(_ s: Span<Cell<CInt>>) -> CInt { 4 }
}


// Elements that are pointers to objects of a foreign reference type.

@cxx @implementation
func clearShapes(_ s: Span<MutableCell<Shape?>>) {}

@cxx @implementation
func sumSides(_ s: Span<Cell<Shape>>) -> CInt { 0 }


// Swift code calls a safe function with a span of cells.

func callers(_ span: Span<CInt>, _ mutableSpan: consuming MutableSpan<CInt>) {
  _ = sumSpan(span.cells())
  _ = numberOfElements(in: span.cells())
  _ = Maths.sum(span.cells())
  fillSpan(mutableSpan.mutableCells(), 1)
}


// The span must be the derived one.

// expected-error@+2{{global function 'mismatchSpan' cannot implement C++ function 'mismatchSpan' because parameter 's' must have type 'Span<Cell<CInt>>'}}{{24-34=Span<Cell<CInt>>}}
@cxx @implementation
func mismatchSpan(_ s: Span<CInt>) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchMutableSpan' cannot implement C++ function 'mismatchMutableSpan' because parameter 's' must have type 'Span<MutableCell<CInt>>'}}{{31-54=Span<MutableCell<CInt>>}}
@cxx @implementation
func mismatchMutableSpan(_ s: inout MutableSpan<CInt>) {}

// expected-error@+2{{global function 'mismatchConstness' cannot implement C++ function 'mismatchConstness' because parameter 's' must have type 'Span<Cell<CInt>>'}}{{29-52=Span<Cell<CInt>>}}
@cxx @implementation
func mismatchConstness(_ s: Span<MutableCell<CInt>>) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchMutability' cannot implement C++ function 'mismatchMutability' because parameter 's' must have type 'Span<MutableCell<CInt>>'}}{{30-46=Span<MutableCell<CInt>>}}
@cxx @implementation
func mismatchMutability(_ s: Span<Cell<CInt>>) {}

// expected-error@+2{{global function 'mismatchElement' cannot implement C++ function 'mismatchElement' because parameter 's' must have type 'Span<Cell<CInt>>'}}{{27-48=Span<Cell<CInt>>}}
@cxx @implementation
func mismatchElement(_ s: Span<Cell<CLongLong>>) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchOptional' cannot implement C++ function 'mismatchOptional' because parameter 's' must have type 'Span<Cell<CInt>>'}}{{28-45=Span<Cell<CInt>>}}
@cxx @implementation
func mismatchOptional(_ s: Span<Cell<CInt>>?) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchPointer' cannot implement C++ function 'mismatchPointer' because parameter 's' must have type 'Span<Cell<UnsafePointer<CInt>?>>'}}{{27-58=Span<Cell<UnsafePointer<CInt>?>>}}
@cxx @implementation
func mismatchPointer(_ s: Span<Cell<UnsafePointer<CInt>>>) -> CInt { 0 }

// expected-error@+2{{global function 'mismatchKept' cannot implement C++ function 'mismatchKept' because parameter 'kept' must have type 'ConstSpanOfInt'}}{{27-43=ConstSpanOfInt}}
@cxx @implementation
func mismatchKept(_ kept: Span<Cell<CInt>>, _ s: Span<Cell<CInt>>) -> CInt { 0 }


// A reference next to the span requires `@unsafe`.

// expected-error@+2{{global function 'missingUnsafe' must be marked '@unsafe' to implement C++ function 'missingUnsafe'}}
@cxx @implementation
func missingUnsafe(
  _ s: Span<Cell<CInt>>,
  _ result: inout CInt // expected-note{{C++ callers may violate exclusive access to 'inout' parameter 'result'}}
) {}


// A `std::span` and a counted pointer have the same safe signature.

// expected-error@+1{{global function 'sameSignature' could implement any of several imported overloads of 'sameSignature' that have the same safe-interop signature}}
@cxx @implementation
func sameSignature(_ s: Span<Cell<CInt>>) -> CInt { 0 }


// No safe-interop signature if the span may escape or is behind a reference.

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'escapingSpan' to a C++ signature}}
@cxx @implementation
func escapingSpan(_ s: Span<Cell<CInt>>) -> CInt { 0 }

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'spanReference' to a C++ signature}}
@unsafe @cxx @implementation
func spanReference(_ s: Span<Cell<CInt>>) -> CInt { 0 }

// No safe-interop signature if the peer cannot name the span or its element,
// a template instantiation that is not behind a type alias.

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'unaliasedSpan' to a C++ signature}}
@cxx @implementation
func unaliasedSpan(_ s: Span<Cell<CInt>>) -> CInt { 0 }

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'aliasTemplateSpan' to a C++ signature}}
@cxx @implementation
func aliasTemplateSpan(_ s: Span<Cell<CInt>>) -> CInt { 0 }

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'unaliasedElement' to a C++ signature}}
@cxx @implementation
func unaliasedElement(_ s: Span<Cell<CInt>>) -> CInt { 0 }

// No safe-interop signature if the elements are objects of a foreign reference
// type, which Swift only has references to.

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'objectElements' to a C++ signature}}
@cxx @implementation
func objectElements(_ s: Span<MutableCell<Shape>>) -> CInt { 0 }

// expected-error@+1{{cannot lower safe-interop '@implementation' of global function 'constObjectElements' to a C++ signature}}
@cxx @implementation
func constObjectElements(_ s: Span<Cell<Shape>>) -> CInt { 0 }
