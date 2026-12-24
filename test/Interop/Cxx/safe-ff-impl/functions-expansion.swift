// The peer generated for a safe `@cxx @implementation` function, which
// defines the C++ function.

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

import Functions


// For a span of cells the pointer is rebound to the cell type.

@cxx @implementation
public func sumSpan(_ p: Span<Cell<CInt>>) -> CInt { 0 }
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |@cxx(sumSpan) @implementation|}}
//   expected-remark@2{{macro content: |public func sumSpan(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return sumSpan(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// A mutable pointee has mutable cells. The span is not passed `inout`.

@cxx @implementation
public func fillSpan(_ p: Span<MutableCell<CInt>>, _ value: CInt) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@cxx(fillSpan) @implementation|}}
//   expected-remark@2{{macro content: |public func fillSpan(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ value: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    fillSpan(_safeArg0, value)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// A `restrict` pointer is a plain span, passed `inout` if it is mutable.

@cxx @implementation
public func sumRestrict(_ p: Span<CInt>) -> CInt { 0 }
// expected-expansion@-1:55{{
//   expected-remark@1{{macro content: |@cxx(sumRestrict) @implementation|}}
//   expected-remark@2{{macro content: |public func sumRestrict(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    return sumRestrict(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@cxx @implementation
public func fillRestrict(_ p: inout MutableSpan<CInt>, _ value: CInt) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@cxx(fillRestrict) @implementation|}}
//   expected-remark@2{{macro content: |public func fillRestrict(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ value: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    fillRestrict(&_safeArg0, value)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@cxx @implementation
public func sumRestrictBytes(_ p: RawSpan) -> CInt { 0 }
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |@cxx(sumRestrictBytes) @implementation|}}
//   expected-remark@2{{macro content: |public func sumRestrictBytes(_ p: UnsafeRawPointer, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    return sumRestrictBytes(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// A pointer that may escape is a buffer pointer, and the call is unsafe.

@cxx @implementation
public func findAny(
  _ p: UnsafeBufferPointer<CInt>, _ values: Span<Cell<CInt>>
) -> UnsafePointer<CInt>? { nil }
// expected-expansion@-1:34{{
//   expected-remark@1{{macro content: |@cxx(findAny) @implementation|}}
//   expected-remark@2{{macro content: |public func findAny(_ p: UnsafePointer<CInt>, _ n: CInt, _ values: UnsafePointer<CInt>, _ m: CInt) -> UnsafePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(m)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: UnsafeRawPointer(values).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count1)|}}
//   expected-remark@9{{macro content: |    return unsafe findAny(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@cxx @implementation
public func sumEscapingShared(
  _ p: UnsafeBufferPointer<CInt>, _ q: Span<Cell<CInt>>
) -> CInt { 0 }
// expected-expansion@-1:16{{
//   expected-remark@1{{macro content: |@cxx(sumEscapingShared) @implementation|}}
//   expected-remark@2{{macro content: |public func sumEscapingShared(_ p: UnsafePointer<CInt>, _ q: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: UnsafeRawPointer(q).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count1)|}}
//   expected-remark@9{{macro content: |    return unsafe sumEscapingShared(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@cxx @implementation
public func sumEscapingBytes(
  _ p: UnsafeRawBufferPointer, _ q: Span<Cell<CInt>>
) -> CInt { 0 }
// expected-expansion@-1:16{{
//   expected-remark@1{{macro content: |@cxx(sumEscapingBytes) @implementation|}}
//   expected-remark@2{{macro content: |public func sumEscapingBytes(_ p: UnsafeRawPointer, _ n: CInt, _ q: UnsafePointer<CInt>, _ m: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(m)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: UnsafeRawPointer(q).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count1)|}}
//   expected-remark@9{{macro content: |    return unsafe sumEscapingBytes(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

// A null pointer needs a count of zero, unless it is `_or_null`.

@cxx @implementation
public func sumNullable(_ p: Span<Cell<CInt>>) -> CInt { 0 }
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |@cxx(sumNullable) @implementation|}}
//   expected-remark@2{{macro content: |public func sumNullable(_ p: UnsafePointer<CInt>?, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(p!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    return sumNullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@cxx @implementation
public func sumOrNull(_ p: Span<Cell<CInt>>?) -> CInt { 0 }
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@cxx(sumOrNull) @implementation|}}
//   expected-remark@2{{macro content: |public func sumOrNull(_ p: UnsafePointer<CInt>?, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<CInt>>? = if unsafe p != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(p!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    return sumOrNull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@cxx @implementation
public func fillOrNull(_ p: Span<MutableCell<CInt>>?, _ value: CInt) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@cxx(fillOrNull) @implementation|}}
//   expected-remark@2{{macro content: |public func fillOrNull(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ value: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<CInt>>? = if unsafe p != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(p!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    fillOrNull(_safeArg0, value)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// A count that is shared, an expression, a constant or a cast.

@cxx @implementation
public func sumShared(
  _ p: Span<Cell<CInt>>, _ q: Span<Cell<CInt>>
) -> CInt { 0 }
// expected-expansion@-1:16{{
//   expected-remark@1{{macro content: |@cxx(sumShared) @implementation|}}
//   expected-remark@2{{macro content: |public func sumShared(_ p: UnsafePointer<CInt>, _ q: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: UnsafeRawPointer(q).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count1)|}}
//   expected-remark@9{{macro content: |    return sumShared(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@cxx @implementation
public func sumScaled(
  _ p: Span<Cell<CInt>>, _ n: CInt, _ scale: CInt
) -> CInt { 0 }
// expected-expansion@-1:16{{
//   expected-remark@1{{macro content: |@cxx(sumScaled) @implementation|}}
//   expected-remark@2{{macro content: |public func sumScaled(_ p: UnsafePointer<CInt>, _ n: CInt, _ scale: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((n * scale))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return sumScaled(_safeArg0, n, scale)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@cxx @implementation
public func sumFour(_ p: Span<Cell<CInt>>) -> CInt { 0 }
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |@cxx(sumFour) @implementation|}}
//   expected-remark@2{{macro content: |public func sumFour(_ p: UnsafePointer<CInt>) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return sumFour(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@cxx @implementation
public func sumCast(_ p: Span<Cell<CInt>>, _ n: CInt) -> CInt { 0 }
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@cxx(sumCast) @implementation|}}
//   expected-remark@2{{macro content: |public func sumCast(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return sumCast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// The peer has the C++ name and calls the Swift name, with its labels.

@cxx(sumRenamed) @implementation
public func sumRenamedImpl(_ p: Span<Cell<CInt>>) -> CInt { 0 }
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@cxx(sumRenamed) @implementation|}}
//   expected-remark@2{{macro content: |public func sumRenamed(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return sumRenamedImpl(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@cxx @implementation
public func sumLabeled(
  values p: Span<Cell<CInt>>, scale: CInt
) -> CInt { 0 }
// expected-expansion@-1:16{{
//   expected-remark@1{{macro content: |@cxx(sumLabeled) @implementation|}}
//   expected-remark@2{{macro content: |public func sumLabeled(_ p: UnsafePointer<CInt>, _ n: CInt, _ scale: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return sumLabeled(values: _safeArg0, scale: scale)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// It has the implementation's access level,

@cxx @implementation
func sumInternal(_ p: Span<Cell<CInt>>) -> CInt { 0 }
// expected-expansion@-1:54{{
//   expected-remark@1{{macro content: |@cxx(sumInternal) @implementation|}}
//   expected-remark@2{{macro content: |internal func sumInternal(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return sumInternal(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@cxx @implementation
private func sumPrivate(_ p: Span<Cell<CInt>>) -> CInt { 0 }
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |@cxx(sumPrivate) @implementation|}}
//   expected-remark@2{{macro content: |private func sumPrivate(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return sumPrivate(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// and is `@unsafe` if the implementation is.

@unsafe @cxx @implementation
public func sumUnsafe(_ p: Span<Cell<CInt>>) -> CInt { 0 }
// expected-expansion@-1:59{{
//   expected-remark@1{{macro content: |@unsafe @cxx(sumUnsafe) @implementation|}}
//   expected-remark@2{{macro content: |public func sumUnsafe(_ p: UnsafePointer<CInt>, _ n: CInt) -> CInt {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(p).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return unsafe sumUnsafe(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}
