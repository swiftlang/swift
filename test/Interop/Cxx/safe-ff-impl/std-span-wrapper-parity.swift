// The derived safe signature has the parameters of the wrapper that forward
// interop generates by default for a `std::span`, except that a span has
// cells for elements.

// RUN: %target-swift-ide-test -print-module -module-to-print=StdSpan \
// RUN:   -source-filename=x \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -Xcc -std=c++20 \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   | %FileCheck %s

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -std=c++20 \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl
// REQUIRES: std_span

import StdSpan


// A span that does not escape is a span, mutable if the element is.

// CHECK: public func sumSpan(_ s: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumSpan(_ s: Span<Cell<CInt>>) -> CInt { 0 }

// CHECK: public func fillSpan(_ s: inout MutableSpan<CInt>, _ value: CInt){{$}}
@cxx @implementation
func fillSpan(_ s: Span<MutableCell<CInt>>, _ value: CInt) {}


// Next to a counted pointer, whose count both drop.

// CHECK: public func dotProduct(_ a: Span<CInt>, _ b: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func dotProduct(_ a: Span<Cell<CInt>>, _ b: Span<Cell<CInt>>) -> CInt { 0 }


// A span that may escape is the imported one in both.

// CHECK: public func sumKept(_ kept: ConstSpanOfInt, _ s: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumKept(_ kept: ConstSpanOfInt, _ s: Span<Cell<CInt>>) -> CInt { 0 }
