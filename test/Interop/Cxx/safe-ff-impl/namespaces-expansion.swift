// The peer generated for a safe `@cxx @implementation` function in an
// extension of a C++ namespace, which defines the member of the namespace.

// RUN: %target-swift-frontend -typecheck -verify %s \
// RUN:   -verify-ignore-unrelated -verify-ignore-macro-note \
// RUN:   -Rmacro-expansions \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import Namespaces


// The peer is a static method. It calls the safe function by its name.

extension Outer {
  @cxx @implementation
  public static func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:62{{
  //   expected-remark@1{{macro content: |@cxx(sum) @implementation|}}
  //   expected-remark@2{{macro content: |public static func sum(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return sum(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// A pointer that may escape is a buffer pointer, and the call is unsafe.

extension Outer {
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

// Another Swift name, argument labels, and `@unsafe`, in a nested namespace.

extension Outer.Inner {
  @unsafe @cxx(onlyInner) @implementation
  static func count(in p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:58{{
  //   expected-remark@1{{macro content: |@unsafe @cxx(onlyInner) @implementation|}}
  //   expected-remark@2{{macro content: |static func onlyInner(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return unsafe count(in: _safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}
