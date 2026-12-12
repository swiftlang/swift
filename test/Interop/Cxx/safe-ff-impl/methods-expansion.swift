// The peer generated for a safe `@cxx @implementation` function in an
// extension of a C++ class, which defines the method of the class.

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

import Methods


// The peer is a static method. It calls the safe function by its name.

extension Stats {
  @cxx @implementation
  public static func fill(_ p: Span<MutableCell<CInt>>, _ value: CInt) {}
  // expected-expansion@-1:74{{
  //   expected-remark@1{{macro content: |@cxx(fill) @implementation|}}
  //   expected-remark@2{{macro content: |public static func fill(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ value: CInt) {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    fill(_safeArg0, value)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// A pointer that may escape is a buffer pointer, and the call is unsafe.

extension Stats {
  @cxx @implementation
  public static func stored(_ p: UnsafeBufferPointer<CInt>) -> CInt { 0 }
  // expected-expansion@-1:74{{
  //   expected-remark@1{{macro content: |@cxx(stored) @implementation|}}
  //   expected-remark@2{{macro content: |public static func stored(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
  //   expected-remark@6{{macro content: |    return unsafe stored(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// Another Swift name and argument labels, in a nested class.

extension Stats.Nested {
  @cxx(sum) @implementation
  static func add(all p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:57{{
  //   expected-remark@1{{macro content: |@cxx(sum) @implementation|}}
  //   expected-remark@2{{macro content: |static func sum(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return add(all: _safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// The peer of a method that is not const is `mutating`, and `@unsafe` as the
// safe function.

extension Stats {
  @unsafe @cxx @implementation
  public mutating func fillMethod(_ p: Span<MutableCell<CInt>>) {}
  // expected-expansion@-1:67{{
  //   expected-remark@1{{macro content: |@unsafe @cxx(fillMethod) @implementation|}}
  //   expected-remark@2{{macro content: |public mutating func fillMethod(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    unsafe fillMethod(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// A const method takes a pointer that may escape as a buffer pointer.

extension Stats {
  @unsafe @cxx @implementation
  public func storedMethod(_ p: UnsafeBufferPointer<CInt>) -> CInt { 0 }
  // expected-expansion@-1:73{{
  //   expected-remark@1{{macro content: |@unsafe @cxx(storedMethod) @implementation|}}
  //   expected-remark@2{{macro content: |public func storedMethod(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
  //   expected-remark@6{{macro content: |    return unsafe storedMethod(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// A `restrict` pointer is a plain span, which the peer passes `inout` if it
// is mutable.

extension Stats {
  @unsafe @cxx @implementation
  public mutating func refillMethod(_ p: inout MutableSpan<CInt>) {}
  // expected-expansion@-1:69{{
  //   expected-remark@1{{macro content: |@unsafe @cxx(refillMethod) @implementation|}}
  //   expected-remark@2{{macro content: |public mutating func refillMethod(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
  //   expected-remark@6{{macro content: |    unsafe refillMethod(&_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// The peer of the non-const overload of a const and a non-const pair has the
// name of the imported method.

extension Stats {
  @unsafe @cxx(both) @implementation
  mutating func bothInPlace(_ p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:65{{
  //   expected-remark@1{{macro content: |@unsafe @cxx(both) @implementation|}}
  //   expected-remark@2{{macro content: |mutating func bothMutating(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return unsafe bothInPlace(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}
