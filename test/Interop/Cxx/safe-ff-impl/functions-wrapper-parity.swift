// The derived safe signature has the parameters of the wrapper that forward
// interop generates by default, with two differences. A span has cells for
// elements unless the pointer is `restrict`, and a count behind a cast is
// kept. Not every function has both. A byte count that does not escape has
// only the wrapper, and a `lifetimebound` parameter only the derived
// signature.

// RUN: %target-swift-ide-test -print-module -module-to-print=Functions \
// RUN:   -source-filename=x \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   | %FileCheck %s

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Functions


// A counted pointer that does not escape is a span, mutable if the pointee is.

// CHECK: public func sumSpan(_ p: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumSpan(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// CHECK: public func fillSpan(_ p: inout MutableSpan<CInt>, _ value: CInt){{$}}
@cxx @implementation
func fillSpan(_ p: Span<MutableCell<CInt>>, _ value: CInt) {}


// A `restrict` pointer is the same span in both.

// CHECK: public func sumRestrict(_ p: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumRestrict(_ p: Span<CInt>) -> CInt { 0 }

// CHECK: public func fillRestrict(_ p: inout MutableSpan<CInt>, _ value: CInt){{$}}
@cxx @implementation
func fillRestrict(_ p: inout MutableSpan<CInt>, _ value: CInt) {}

// CHECK: public func sumRestrictBytes(_ p: RawSpan) -> CInt{{$}}
@cxx @implementation
func sumRestrictBytes(_ p: RawSpan) -> CInt { 0 }

// CHECK: public func fillRestrictBytes(_ p: inout MutableRawSpan, _ value: CInt){{$}}
@cxx @implementation
func fillRestrictBytes(_ p: inout MutableRawSpan, _ value: CInt) {}


// One that may escape is the same buffer pointer in both.

// CHECK: public func findAny(_ p: UnsafeBufferPointer<CInt>, _ values: Span<CInt>) -> UnsafePointer<CInt>?{{$}}
@cxx @implementation
func findAny(
  _ p: UnsafeBufferPointer<CInt>, _ values: Span<Cell<CInt>>
) -> UnsafePointer<CInt>? { nil }

// CHECK: public func elementAfter(_ p: UnsafeMutableBufferPointer<CInt>, _ prefix: Span<CInt>) -> UnsafeMutablePointer<CInt>{{$}}
@cxx @implementation
func elementAfter(
  _ p: UnsafeMutableBufferPointer<CInt>, _ prefix: Span<Cell<CInt>>
) -> UnsafeMutablePointer<CInt> { fatalError() }

// CHECK: public func sumEscapingShared(_ p: UnsafeBufferPointer<CInt>, _ q: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumEscapingShared(
  _ p: UnsafeBufferPointer<CInt>, _ q: Span<Cell<CInt>>
) -> CInt { 0 }

// CHECK: public func sumEscapingBytes(_ p: UnsafeRawBufferPointer, _ q: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumEscapingBytes(
  _ p: UnsafeRawBufferPointer, _ q: Span<Cell<CInt>>
) -> CInt { 0 }

// CHECK: public func sumBuffer(_ p: UnsafeBufferPointer<CInt>) -> CInt{{$}}
@cxx @implementation
func sumBuffer(_ p: UnsafeBufferPointer<CInt>) -> CInt { 0 }


// The span is optional only for an `_or_null` pointer declared nullable.

// CHECK: public func sumNullable(_ p: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumNullable(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// CHECK: public func sumUnspecified(_ p: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumUnspecified(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// CHECK: public func sumOrNull(_ p: Span<CInt>?) -> CInt{{$}}
@cxx @implementation
func sumOrNull(_ p: Span<Cell<CInt>>?) -> CInt { 0 }

// CHECK: public func sumOrNullUnspecified(_ p: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumOrNullUnspecified(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// CHECK: public func fillOrNull(_ p: inout MutableSpan<CInt>?, _ value: CInt){{$}}
@cxx @implementation
func fillOrNull(_ p: Span<MutableCell<CInt>>?, _ value: CInt) {}

// A parameter that is exactly a count is dropped.

// CHECK: public func sumShared(_ p: Span<CInt>, _ q: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumShared(
  _ p: Span<Cell<CInt>>, _ q: Span<Cell<CInt>>
) -> CInt { 0 }

// CHECK: public func sumScaled(_ p: Span<CInt>, _ n: CInt, _ scale: CInt) -> CInt{{$}}
@cxx @implementation
func sumScaled(
  _ p: Span<Cell<CInt>>, _ n: CInt, _ scale: CInt
) -> CInt { 0 }

// CHECK: public func sumFour(_ p: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumFour(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// The wrapper drops a count behind a cast, which the derived signature keeps.
// CHECK: public func sumCast(_ p: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumCast(_ p: Span<Cell<CInt>>, _ n: CInt) -> CInt { 0 }

// CHECK: public func sumCountFirst(_ p: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumCountFirst(_ p: Span<Cell<CInt>>) -> CInt { 0 }

// CHECK: public func sumLongCount(_ p: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumLongCount(_ p: Span<Cell<CInt>>) -> CInt { 0 }


// Parameters that are not transformed are the imported ones.

// CHECK: public func sumWithPair(_ p: Span<CInt>, _ pair: Pair) -> CInt{{$}}
@cxx @implementation
func sumWithPair(_ p: Span<Cell<CInt>>, _ pair: Pair) -> CInt { 0 }

// CHECK: public func sumWithTracked(_ tracked: Tracked, _ p: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumWithTracked(
  _ tracked: Tracked, _ p: Span<Cell<CInt>>
) -> CInt { 0 }

// CHECK: public func sumWithNode(_ node: SafeNode, _ p: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func sumWithNode(_ node: SafeNode, _ p: Span<Cell<CInt>>) -> CInt { 0 }

// CHECK: public func fillThenSum(_ p: inout MutableSpan<CInt>, _ q: Span<CInt>) -> CInt{{$}}
@cxx @implementation
func fillThenSum(
  _ p: Span<MutableCell<CInt>>, _ q: Span<Cell<CInt>>
) -> CInt { 0 }
