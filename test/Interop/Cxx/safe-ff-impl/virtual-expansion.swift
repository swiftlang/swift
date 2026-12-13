// The peer generated for a safe `@cxx @implementation` function that
// implements a virtual C++ method. It is the only caller of the function,
// which it calls on `self`.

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

import Virtual


// The peer has the name of the C++ method. The function, whatever its Swift
// name, is found through `self` only. One that implements a method that is
// not virtual is called by its name alone.

extension Shape {
  @cxx @implementation
  public func area(_ p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:56{{
  //   expected-remark@1{{macro content: |@cxx(area) @implementation|}}
  //   expected-remark@2{{macro content: |public func area(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return self.area(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}

  @cxx(fill) @implementation
  func fillImpl(_ p: Span<MutableCell<CInt>>) {}
  // expected-expansion@-1:49{{
  //   expected-remark@1{{macro content: |@cxx(fill) @implementation|}}
  //   expected-remark@2{{macro content: |func fill(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    self.fillImpl(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}

  @cxx @implementation
  func plain(_ p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:50{{
  //   expected-remark@1{{macro content: |@cxx(plain) @implementation|}}
  //   expected-remark@2{{macro content: |func plain(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return plain(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// The peer of an override in a Swift subclass is an override.

extension Square {
  @cxx @implementation
  override func area(_ p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:58{{
  //   expected-remark@1{{macro content: |@cxx(area) @implementation|}}
  //   expected-remark@2{{macro content: |override func area(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return self.area(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}

  @cxx @implementation
  func corners(_ p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:52{{
  //   expected-remark@1{{macro content: |@cxx(corners) @implementation|}}
  //   expected-remark@2{{macro content: |func corners(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return self.corners(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// A base class that is not the primary one is not a superclass in Swift.

extension Multi {
  @cxx @implementation
  func fromSecond(_ p: Span<Cell<CInt>>) -> CInt { 0 }
  // expected-expansion@-1:55{{
  //   expected-remark@1{{macro content: |@cxx(fromSecond) @implementation|}}
  //   expected-remark@2{{macro content: |func fromSecond(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    return self.fromSecond(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// A virtual method of a value type.

extension Animal {
  @unsafe @cxx @implementation
  mutating func feed(_ p: Span<MutableCell<CInt>>) {}
  // expected-expansion@-1:54{{
  //   expected-remark@1{{macro content: |@unsafe @cxx(feed) @implementation|}}
  //   expected-remark@2{{macro content: |mutating func feed(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
  //   expected-remark@6{{macro content: |    unsafe self.feed(_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}

// A `restrict` pointer is a plain span, which the peer passes `inout` if it
// is mutable.

extension Painter {
  @cxx @implementation
  public func paint(_ p: inout MutableSpan<CInt>) {}
  // expected-expansion@-1:53{{
  //   expected-remark@1{{macro content: |@cxx(paint) @implementation|}}
  //   expected-remark@2{{macro content: |public func paint(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
  //   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
  //   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
  //   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
  //   expected-remark@6{{macro content: |    self.paint(&_safeArg0)|}}
  //   expected-remark@7{{macro content: |}|}}
  // }}
}
