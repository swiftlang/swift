// The peer generated for a safe `@cxx @implementation` function that takes a
// `std::span` has the `std::span` for a parameter and builds the span of
// cells from its `data()` and `size()`.

// RUN: %target-swift-frontend -typecheck -verify %s \
// RUN:   -verify-ignore-unrelated -verify-ignore-macro-note \
// RUN:   -Rmacro-expansions \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -std=c++20 \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl
// REQUIRES: std_span

import StdSpan


// The pointer is rebound to the cell type. An empty `std::span` may have no
// pointer, which gives an empty span.

@cxx @implementation
public func sumSpan(_ s: Span<Cell<CInt>>) -> CInt { 0 }
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |@cxx(sumSpan) @implementation|}}
//   expected-remark@2{{macro content: |public func sumSpan(_ s: ConstSpanOfInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@5{{macro content: |    return sumSpan(_safeArg0)|}}
//   expected-remark@6{{macro content: |}|}}
// }}

@cxx @implementation
public func fillSpan(_ s: Span<MutableCell<CInt>>, _ value: CInt) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@cxx(fillSpan) @implementation|}}
//   expected-remark@2{{macro content: |public func fillSpan(_ s: SpanOfInt, _ value: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@5{{macro content: |    fillSpan(_safeArg0, value)|}}
//   expected-remark@6{{macro content: |}|}}
// }}

// Another Swift name and an argument label.

@cxx(countSpan) @implementation
func numberOfElements(in s: Span<Cell<CInt>>) -> CInt { CInt(s.count) }
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@cxx(countSpan) @implementation|}}
//   expected-remark@2{{macro content: |internal func countSpan(_ s: ConstSpanOfInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@5{{macro content: |    return numberOfElements(in: _safeArg0)|}}
//   expected-remark@6{{macro content: |}|}}
// }}

// Two spans, and a span next to a counted pointer.

@cxx @implementation
func copySpan(
  _ destination: Span<MutableCell<CInt>>, _ source: Span<Cell<CInt>>
) {}
// expected-expansion@-1:5{{
//   expected-remark@1{{macro content: |@cxx(copySpan) @implementation|}}
//   expected-remark@2{{macro content: |internal func copySpan(_ destination: SpanOfInt, _ source: ConstSpanOfInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(destination.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe destination.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@5{{macro content: |    let _count1 = Int(source.size())|}}
//   expected-remark@6{{macro content: |    let _safeArg1 = if let _data1 = unsafe source.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data1).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count1) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    copySpan(_safeArg0, _safeArg1)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@cxx @implementation
func dotProduct(_ a: Span<Cell<CInt>>, _ b: Span<Cell<CInt>>) -> CInt { 0 }
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@cxx(dotProduct) @implementation|}}
//   expected-remark@2{{macro content: |internal func dotProduct(_ a: ConstSpanOfInt, _ b: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(a.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe a.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@5{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@6{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@7{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: UnsafeRawPointer(b).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count1)|}}
//   expected-remark@8{{macro content: |    return dotProduct(_safeArg0, _safeArg1)|}}
//   expected-remark@9{{macro content: |}|}}
// }}

// A reference next to the span.

@unsafe @cxx @implementation
func sumInto(_ s: Span<Cell<CInt>>, _ result: inout CInt) {}
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |@unsafe @cxx(sumInto) @implementation|}}
//   expected-remark@2{{macro content: |internal func sumInto(_ s: ConstSpanOfInt, _ result: inout CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@5{{macro content: |    unsafe sumInto(_safeArg0, &result)|}}
//   expected-remark@6{{macro content: |}|}}
// }}

// A buffer pointer next to the span.

@cxx @implementation
func sumStored(_ s: Span<Cell<CInt>>, _ p: UnsafeBufferPointer<CInt>) -> CInt {
  0
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@cxx(sumStored) @implementation|}}
//   expected-remark@2{{macro content: |internal func sumStored(_ s: ConstSpanOfInt, _ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@5{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@6{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@7{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: p, count: _count1)|}}
//   expected-remark@8{{macro content: |    return unsafe sumStored(_safeArg0, _safeArg1)|}}
//   expected-remark@9{{macro content: |}|}}
// }}

// A mutable span for a `restrict` pointer next to the span.

@cxx @implementation
func copyRestrict(_ s: Span<Cell<CInt>>, _ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@cxx(copyRestrict) @implementation|}}
//   expected-remark@2{{macro content: |internal func copyRestrict(_ s: ConstSpanOfInt, _ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@5{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@6{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@7{{macro content: |    var _safeArg1 = unsafe MutableSpan(_unsafeStart: p, count: _count1)|}}
//   expected-remark@8{{macro content: |    copyRestrict(_safeArg0, &_safeArg1)|}}
//   expected-remark@9{{macro content: |}|}}
// }}

// A span that may escape is passed on as it is.

@cxx @implementation
func sumKept(_ kept: ConstSpanOfInt, _ s: Span<Cell<CInt>>) -> CInt { 0 }
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@cxx(sumKept) @implementation|}}
//   expected-remark@2{{macro content: |internal func sumKept(_ kept: ConstSpanOfInt, _ s: ConstSpanOfInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@5{{macro content: |    return unsafe sumKept(kept, _safeArg0)|}}
//   expected-remark@6{{macro content: |}|}}
// }}

// The element is named with its type alias. A cell of a pointer is unsafe.

@cxx @implementation
func sumBoxes(_ s: Span<Cell<IntBox>>) -> CInt { 0 }
// expected-expansion@-1:53{{
//   expected-remark@1{{macro content: |@cxx(sumBoxes) @implementation|}}
//   expected-remark@2{{macro content: |internal func sumBoxes(_ s: ConstSpanOfIntBox) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<IntBox>.self), count: _count0) } else { Span<Swift::Cell<IntBox>>() }|}}
//   expected-remark@5{{macro content: |    return sumBoxes(_safeArg0)|}}
//   expected-remark@6{{macro content: |}|}}
// }}

@cxx @implementation
func countNonNull(_ s: Span<Cell<UnsafePointer<CInt>?>>) -> CInt { 0 }
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@cxx(countNonNull) @implementation|}}
//   expected-remark@2{{macro content: |internal func countNonNull(_ s: ConstSpanOfPointer) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<UnsafePointer<CInt>?>.self), count: _count0) } else { unsafe Span<Swift::Cell<UnsafePointer<CInt>?>>() }|}}
//   expected-remark@5{{macro content: |    return unsafe countNonNull(_safeArg0)|}}
//   expected-remark@6{{macro content: |}|}}
// }}

// A fixed extent, and a type alias in a namespace.

@cxx @implementation
func fillFour(_ s: Span<MutableCell<CInt>>) {}
// expected-expansion@-1:47{{
//   expected-remark@1{{macro content: |@cxx(fillFour) @implementation|}}
//   expected-remark@2{{macro content: |internal func fillFour(_ s: SpanOfFourInts) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
//   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@5{{macro content: |    fillFour(_safeArg0)|}}
//   expected-remark@6{{macro content: |}|}}
// }}

extension Maths {
  @cxx @implementation
  static func sum(_ s: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:55{{
  //   expected-remark@1{{macro content: |@cxx(sum) @implementation|}}
  //   expected-remark@2{{macro content: |static func sum(_ s: Maths.Ints) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
  //   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
  //   expected-remark@5{{macro content: |    return sum(_safeArg0)|}}
  //   expected-remark@6{{macro content: |}|}}
  // }}
}

// A method of a value type, and a virtual one of a foreign reference type
// with its override.

extension Accumulator {
  @unsafe @cxx @implementation
  mutating func add(_ s: Span<Cell<CInt>>) {}
  // expected-expansion@-1:46{{
  //   expected-remark@1{{macro content: |@unsafe @cxx(add) @implementation|}}
  //   expected-remark@2{{macro content: |mutating func add(_ s: ConstSpanOfInt) {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
  //   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
  //   expected-remark@5{{macro content: |    unsafe add(_safeArg0)|}}
  //   expected-remark@6{{macro content: |}|}}
  // }}
}

extension Shape {
  @cxx @implementation
  func area(_ s: Span<Cell<CInt>>) -> CInt { sides }
  // expected-expansion@-1:53{{
  //   expected-remark@1{{macro content: |@cxx(area) @implementation|}}
  //   expected-remark@2{{macro content: |func area(_ s: ConstSpanOfInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
  //   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
  //   expected-remark@5{{macro content: |    return self.area(_safeArg0)|}}
  //   expected-remark@6{{macro content: |}|}}
  // }}
}

extension Square {
  @cxx @implementation
  override func area(_ s: Span<Cell<CInt>>) -> CInt { 4 }
  // expected-expansion@-1:58{{
  //   expected-remark@1{{macro content: |@cxx(area) @implementation|}}
  //   expected-remark@2{{macro content: |override func area(_ s: ConstSpanOfInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(s.size())|}}
  //   expected-remark@4{{macro content: |    let _safeArg0 = if let _data0 = unsafe s.data() { unsafe Span(_unsafeStart: UnsafeRawPointer(_data0).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
  //   expected-remark@5{{macro content: |    return self.area(_safeArg0)|}}
  //   expected-remark@6{{macro content: |}|}}
  // }}
}
