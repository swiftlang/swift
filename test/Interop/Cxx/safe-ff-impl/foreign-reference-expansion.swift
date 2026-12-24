// The peer generated for a safe `@cxx @implementation` function in an
// extension of a C++ foreign reference type, which defines the method of the
// class.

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

import ForeignReference


// The peer of a method that is not const is not `mutating`, as the type is a
// class. It calls the safe function by its name.

extension Counter {
  @cxx @implementation
  public func add(_ p: Span<Cell<CInt>>) {}
  // expected-expansion@-1:44{{
  //   expected-remark@1{{macro content: |@cxx(add) @implementation|}}
  //   expected-remark@2{{macro content: |public func add(_ p: UnsafePointer<CInt>, _ n: CInt) {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    add(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// A pointer that may escape is a buffer pointer, and the call is unsafe.

extension Counter {
  @cxx @implementation
  public func stored(_ p: UnsafeBufferPointer<CInt>) -> CInt { 0 }
  // expected-expansion@-1:67{{
  //   expected-remark@1{{macro content: |@cxx(stored) @implementation|}}
  //   expected-remark@2{{macro content: |public func stored(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
  //   expected-remark@6{{macro content: |    return unsafe stored(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// Objects of the class are forwarded, and a result of the class is returned,
// as they are.

extension Counter {
  @cxx @implementation
  static func larger(_ p: Span<Cell<CInt>>, _ first: Counter, _ second: Counter) -> Counter { first }
  // expected-expansion@-1:102{{
  //   expected-remark@1{{macro content: |@cxx(larger) @implementation|}}
  //   expected-remark@2{{macro content: |static func larger(_ p: UnsafePointer<CInt>, _ n: CInt, _ first: Counter, _ second: Counter) -> Counter {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return larger(_safeArg0, first, second)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}

  @cxx @implementation
  func joinReference(_ p: Span<Cell<CInt>>, _ other: borrowing Counter) -> CInt { 0 }
  // expected-expansion@-1:86{{
  //   expected-remark@1{{macro content: |@cxx(joinReference) @implementation|}}
  //   expected-remark@2{{macro content: |func joinReference(_ p: UnsafePointer<CInt>, _ n: CInt, _ other: borrowing Counter) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return joinReference(_safeArg0, other)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// The peer of a method that hides a method of a base class, implemented
// under another Swift name, calls that name.

extension Base {
  @cxx @implementation
  func hiddenToo(_ p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:54{{
  //   expected-remark@1{{macro content: |@cxx(hiddenToo) @implementation|}}
  //   expected-remark@2{{macro content: |func hiddenToo(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return hiddenToo(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

extension Derived {
  @cxx(hiddenToo) @implementation
  func hiddenTooInDerived(_ p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:63{{
  //   expected-remark@1{{macro content: |@cxx(hiddenToo) @implementation|}}
  //   expected-remark@2{{macro content: |func hiddenToo(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return hiddenTooInDerived(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}
