// The peer generated for a safe `@cxx @implementation` function that takes a
// C++ reference spells the reference as the safe function does and forwards
// it.

// RUN: %target-swift-frontend -typecheck -verify %s \
// RUN:   -verify-ignore-unrelated -verify-ignore-macro-note \
// RUN:   -Rmacro-expansions \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import References


// A const reference is `borrowing` in the peer.

@unsafe @cxx @implementation
public func fillFrom(_ p: Span<MutableCell<CInt>>, _ value: borrowing CInt) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@unsafe @cxx(fillFrom) @implementation|}}
//   expected-remark@2{{macro content: |public func fillFrom(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ value: borrowing CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe fillFrom(_safeArg0, value)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// A reference that is not const is `inout` in the peer, which passes it on.

@unsafe @cxx @implementation
public func countInto(_ p: Span<Cell<CInt>>, _ counter: inout CInt) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@unsafe @cxx(countInto) @implementation|}}
//   expected-remark@2{{macro content: |public func countInto(_ p: UnsafePointer<CInt>, _ n: CInt, _ counter: inout CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe countInto(_safeArg0, &counter)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// A reference next to a buffer pointer.

@unsafe @cxx @implementation
public func storeInto(
  _ p: UnsafeMutableBufferPointer<CInt>, _ counter: inout CInt
) {}
// expected-expansion@-1:5{{
//   expected-remark@1{{macro content: |@unsafe @cxx(storeInto) @implementation|}}
//   expected-remark@2{{macro content: |public func storeInto(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ counter: inout CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe storeInto(_safeArg0, &counter)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// A const reference next to a mutable span, which the peer passes `inout`.

@unsafe @cxx @implementation
public func refillFrom(_ p: inout MutableSpan<CInt>, _ value: borrowing CInt) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@unsafe @cxx(refillFrom) @implementation|}}
//   expected-remark@2{{macro content: |public func refillFrom(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ value: borrowing CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe refillFrom(&_safeArg0, value)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// Two references, another Swift name and argument labels.

@unsafe @cxx(scaleInto) @implementation
func scale(
  _ p: Span<Cell<CInt>>, by factor: borrowing CInt, into result: inout CInt
) {}
// expected-expansion@-1:5{{
//   expected-remark@1{{macro content: |@unsafe @cxx(scaleInto) @implementation|}}
//   expected-remark@2{{macro content: |internal func scaleInto(_ p: UnsafePointer<CInt>, _ n: CInt, _ factor: borrowing CInt, _ result: inout CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe scale(_safeArg0, by: factor, into: &result)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// For the object of a foreign reference type the peer is not `@unsafe`.

@cxx @implementation
func sumNode(_ p: Span<Cell<CInt>>, _ node: borrowing Node) -> CInt { 0 }
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@cxx(sumNode) @implementation|}}
//   expected-remark@2{{macro content: |internal func sumNode(_ p: UnsafePointer<CInt>, _ n: CInt, _ node: borrowing Node) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return sumNode(_safeArg0, node)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@cxx @implementation
func storeNode(_ p: Span<Cell<CInt>>, _ node: Node) {}
// expected-expansion@-1:55{{
//   expected-remark@1{{macro content: |@cxx(storeNode) @implementation|}}
//   expected-remark@2{{macro content: |internal func storeNode(_ p: UnsafePointer<CInt>, _ n: CInt, _ node: Node) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    storeNode(_safeArg0, node)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// A method that is not const, with an object of its class.

extension Accumulator {
  @unsafe @cxx @implementation
  mutating func drain(_ p: Span<Cell<CInt>>, _ other: inout Accumulator) {}
  // expected-expansion@-1:76{{
  //   expected-remark@1{{macro content: |@unsafe @cxx(drain) @implementation|}}
  //   expected-remark@2{{macro content: |mutating func drain(_ p: UnsafePointer<CInt>, _ n: CInt, _ other: inout Accumulator) {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    unsafe drain(_safeArg0, &other)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}
