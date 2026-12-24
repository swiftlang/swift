// The peer generated for a safe `@cxx @implementation` function in an
// extension of a `Ref` of a cell. It is declared in the same extension and
// defines the method of the C++ class.

// RUN: %target-swift-frontend -typecheck -verify %s \
// RUN:   -verify-ignore-unrelated -verify-ignore-macro-note \
// RUN:   -Rmacro-expansions \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -strict-memory-safety \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import CellSelf


// The peer of a const method is not `@unsafe`. It calls the safe function by
// its name.

extension Ref<Cell<Counter>> {
  @cxx @implementation
  public func sum(_ p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:55{{
  //   expected-remark@1{{macro content: |@cxx(sum) @implementation|}}
  //   expected-remark@2{{macro content: |public func sum(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return sum(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// The peer of a method that is not const is not `mutating`.

extension Ref<MutableCell<Counter>> {
  @cxx @implementation
  public func fill(_ p: Span<MutableCell<CInt>>) {}
  // expected-expansion@-1:52{{
  //   expected-remark@1{{macro content: |@cxx(fill) @implementation|}}
  //   expected-remark@2{{macro content: |public func fill(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    fill(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// The peer of the non-const overload of a const and a non-const pair has the
// name of the imported method.

extension Ref<MutableCell<Counter>> {
  @cxx @implementation
  func which(_ p: Span<Cell<CInt>>) -> CInt { 1 }
  // expected-expansion@-1:50{{
  //   expected-remark@1{{macro content: |@cxx(which) @implementation|}}
  //   expected-remark@2{{macro content: |func whichMutating(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return which(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// Another Swift name and argument labels.

extension Ref<Cell<Counter>> {
  @cxx(weighted) @implementation
  func scale(values p: Span<Cell<CInt>>, by weight: CInt) -> CInt { 0 }
  // expected-expansion@-1:72{{
  //   expected-remark@1{{macro content: |@cxx(weighted) @implementation|}}
  //   expected-remark@2{{macro content: |func weighted(_ p: UnsafePointer<CInt>, _ n: CInt, _ weight: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return scale(values: _safeArg0, by: weight)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// A reference next to the pointer. The peer is `@unsafe` as the safe
// function.

extension Ref<Cell<Counter>> {
  @unsafe @cxx @implementation
  func sumInto(_ result: inout CInt, _ p: Span<Cell<CInt>>) {}
  // expected-expansion@-1:63{{
  //   expected-remark@1{{macro content: |@unsafe @cxx(sumInto) @implementation|}}
  //   expected-remark@2{{macro content: |func sumInto(_ result: inout CInt, _ p: UnsafePointer<CInt>, _ n: CInt) {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    unsafe sumInto(&result, _safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// The peer of a virtual method calls the safe function on `self`.

extension Ref<Cell<Shape>> {
  @cxx @implementation
  func area(_ p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:49{{
  //   expected-remark@1{{macro content: |@cxx(area) @implementation|}}
  //   expected-remark@2{{macro content: |func area(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return self.area(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}
