// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// Check the implementations and their generated peers. The diagnostics in
// test.h, which might include remarks for the SafeFFCall wrappers of the C
// declarations, are ignored here.
// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-ignore-unrelated -enable-experimental-feature SafeForeignFunctionImpl

// Check the diagnostics in test.h. header_diagnostics.swift uses none of the C
// functions, so no wrapper is expanded.
// RUN: %target-verify-safe-ff-impl %t/header_diagnostics.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

// Checks the expansion of the `_AddSafeFFImplPeer` macro for
// `@c @implementation` functions implementing C functions with a
// `__counted_by` or `__counted_by_or_null` pointer parameter whose pointee is
// `const`.
//
// Each test function is named after its C declaration:
//
//   <attribute>_<pointee>_const[_ne][_<nullability>][_<count>]
//       [_<result>][_impl_explicit_unsafe]
//
// All parts except <result> and `impl_explicit_unsafe` describe the
// `__counted_by` or `__counted_by_or_null` parameter.
//
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`.
// - <pointee>: `int`, `byte` (`unsigned char`) or `struct` (`struct point`).
// - `const`: the pointee is `const`.
// - `ne`: the parameter is `__noescape`.
// - <nullability>: `nonnull` for `_Nonnull` or `nullable` for `_Nullable`.
//   Omitted if the nullability is unspecified.
// - <count>: `compound` for `size * len`; `compound_half_shared` for
//   `size * len`, where `len` also bounds another pointer parameter,
//   `void *__sized_by(len) y`; or `neg` for `-size`. Omitted for a plain
//   count, `len`.
// - <result>: `result_nonnull` for a `const char * _Nonnull` result or
//   `result_nullable` for a `const char * _Nullable` one. Omitted for a
//   `void` result.
// - `impl_explicit_unsafe`: the Swift implementation is explicitly marked
//   `@unsafe`. `impl` marks a part that describes the Swift implementation
//   rather than the C declaration.

//--- test.swift

// -----------------------------------------------------------------------
// UnsafeBufferPointer variants (no __noescape on the C declaration)
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_const(_ x: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull(_ x: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable(_ x: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Span of cells variants (__noescape on the C declaration)
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_const_ne(_ x: Span<Cell<CInt>>) {}
// expected-expansion@-1:54{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull(_ x: Span<Cell<CInt>>) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable(_ x: Span<Cell<CInt>>) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// UnsafeBufferPointer + __counted_by_or_null
// -----------------------------------------------------------------------
@c @implementation
public func cbon_int_const(_ x: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable(_ x: UnsafeBufferPointer<CInt>?) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull(_ x: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Span of cells + __counted_by_or_null + __noescape
// -----------------------------------------------------------------------
@c @implementation
public func cbon_int_const_ne(_ x: Span<Cell<CInt>>) {}
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable(_ x: Span<Cell<CInt>>?) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<CInt>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull(_ x: Span<Cell<CInt>>) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Implementations with safe parameters that the peer must still call with
// `unsafe`, because their result type is unsafe or they're marked `@unsafe`.
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_const_ne_nonnull_result_nonnull(_ x: Span<Cell<CInt>>) -> UnsafePointer<CChar> {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_result_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) -> UnsafePointer<CChar> {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return unsafe cb_int_const_ne_nonnull_result_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_result_nullable(_ x: Span<Cell<CInt>>) -> UnsafePointer<CChar>? {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_result_nullable(_ x: UnsafePointer<CInt>, _ len: CInt) -> UnsafePointer<CChar>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return unsafe cb_int_const_ne_nonnull_result_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@unsafe @c @implementation
public func cb_int_const_ne_nonnull_impl_explicit_unsafe(_ x: Span<Cell<CInt>>) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_impl_explicit_unsafe(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_ne_nonnull_impl_explicit_unsafe(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_result_nonnull(_ x: Span<Cell<CInt>>) -> UnsafePointer<CChar> {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_result_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) -> UnsafePointer<CChar> {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return unsafe cbon_int_const_ne_nonnull_result_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_result_nullable(_ x: Span<Cell<CInt>>) -> UnsafePointer<CChar>? {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_result_nullable(_ x: UnsafePointer<CInt>, _ len: CInt) -> UnsafePointer<CChar>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return unsafe cbon_int_const_ne_nonnull_result_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@unsafe @c @implementation
public func cbon_int_const_ne_nonnull_impl_explicit_unsafe(_ x: Span<Cell<CInt>>) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_impl_explicit_unsafe(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_ne_nonnull_impl_explicit_unsafe(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Every other combination of attribute, pointee, __noescape, nullability
// and count shape.
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_const_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_compound(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:139{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_compound_half_shared(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_neg(_ x: UnsafePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_compound(_ x: Span<Cell<CInt>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_compound_half_shared(_ x: Span<Cell<CInt>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:125{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_neg(_ x: Span<Cell<CInt>>, _ size: CInt) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_compound(_ x: Span<Cell<CInt>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_compound(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_compound_half_shared(_ x: Span<Cell<CInt>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_neg(_ x: Span<Cell<CInt>>, _ size: CInt) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_neg(_ x: UnsafePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_compound(_ x: Span<Cell<CInt>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_compound_half_shared(_ x: Span<Cell<CInt>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:134{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_neg(_ x: Span<Cell<CInt>>, _ size: CInt) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// A one-byte pointee maps to a typed buffer or span, unlike with `__sized_by`.
@c @implementation
public func cb_byte_const(_ x: UnsafeBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nonnull(_ x: UnsafeBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nonnull(_ x: UnsafePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nonnull_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nonnull_compound(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:149{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nonnull_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_byte_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nonnull_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nonnull_neg(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nullable(_ x: UnsafeBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nullable(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nullable_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nullable_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:150{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nullable_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nullable_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nullable_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne(_ x: Span<Cell<CUnsignedChar>>) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_compound(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_compound_half_shared(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_neg(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nonnull(_ x: Span<Cell<CUnsignedChar>>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nonnull(_ x: UnsafePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nonnull_compound(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nonnull_compound(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nonnull_compound_half_shared(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_byte_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nonnull_neg(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nonnull_neg(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nullable(_ x: Span<Cell<CUnsignedChar>>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nullable(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nullable_compound(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nullable_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nullable_compound_half_shared(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nullable_neg(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nullable_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const(_ x: UnsafeBufferPointer<point>) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nonnull(_ x: UnsafeBufferPointer<point>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nonnull(_ x: UnsafePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nonnull_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nonnull_compound(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nonnull_compound_half_shared(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_struct_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nonnull_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nonnull_neg(_ x: UnsafePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nullable(_ x: UnsafeBufferPointer<point>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nullable(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nullable_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nullable_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nullable_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nullable_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nullable_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne(_ x: Span<Cell<point>>) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_compound(_ x: Span<Cell<point>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_compound_half_shared(_ x: Span<Cell<point>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:129{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_neg(_ x: Span<Cell<point>>, _ size: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nonnull(_ x: Span<Cell<point>>) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nonnull(_ x: UnsafePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nonnull_compound(_ x: Span<Cell<point>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nonnull_compound(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nonnull_compound_half_shared(_ x: Span<Cell<point>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_struct_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nonnull_neg(_ x: Span<Cell<point>>, _ size: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nonnull_neg(_ x: UnsafePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nullable(_ x: Span<Cell<point>>) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nullable(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nullable_compound(_ x: Span<Cell<point>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nullable_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nullable_compound_half_shared(_ x: Span<Cell<point>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:138{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nullable_neg(_ x: Span<Cell<point>>, _ size: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nullable_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_compound(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_compound_half_shared(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_neg(_ x: UnsafePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_compound(_ x: UnsafeBufferPointer<CInt>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CInt>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_neg(_ x: UnsafeBufferPointer<CInt>?, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_compound(_ x: Span<Cell<CInt>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_compound_half_shared(_ x: Span<Cell<CInt>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:127{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_neg(_ x: Span<Cell<CInt>>, _ size: CInt) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_compound(_ x: Span<Cell<CInt>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_compound(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_compound_half_shared(_ x: Span<Cell<CInt>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_neg(_ x: Span<Cell<CInt>>, _ size: CInt) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_neg(_ x: UnsafePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_compound(_ x: Span<Cell<CInt>>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<CInt>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_compound_half_shared(_ x: Span<Cell<CInt>>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<CInt>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_neg(_ x: Span<Cell<CInt>>?, _ size: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<CInt>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const(_ x: UnsafeBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nonnull(_ x: UnsafeBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nonnull(_ x: UnsafePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nonnull_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nonnull_compound(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:151{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nonnull_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nonnull_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nonnull_neg(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nullable(_ x: UnsafeBufferPointer<CUnsignedChar>?) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nullable(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nullable_compound(_ x: UnsafeBufferPointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nullable_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:153{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nullable_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nullable_neg(_ x: UnsafeBufferPointer<CUnsignedChar>?, _ size: CInt) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nullable_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne(_ x: Span<Cell<CUnsignedChar>>) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_compound(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_compound_half_shared(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_neg(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::Cell<CUnsignedChar>>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nonnull(_ x: Span<Cell<CUnsignedChar>>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nonnull(_ x: UnsafePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nonnull_compound(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nonnull_compound(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nonnull_compound_half_shared(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nonnull_neg(_ x: Span<Cell<CUnsignedChar>>, _ size: CInt) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nonnull_neg(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nullable(_ x: Span<Cell<CUnsignedChar>>?) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nullable(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<CUnsignedChar>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nullable_compound(_ x: Span<Cell<CUnsignedChar>>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nullable_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<CUnsignedChar>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nullable_compound_half_shared(_ x: Span<Cell<CUnsignedChar>>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:147{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<CUnsignedChar>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nullable_neg(_ x: Span<Cell<CUnsignedChar>>?, _ size: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nullable_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<CUnsignedChar>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<CUnsignedChar>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const(_ x: UnsafeBufferPointer<point>) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nonnull(_ x: UnsafeBufferPointer<point>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nonnull(_ x: UnsafePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nonnull_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nonnull_compound(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nonnull_compound_half_shared(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nonnull_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nonnull_neg(_ x: UnsafePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nullable(_ x: UnsafeBufferPointer<point>?) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nullable(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nullable_compound(_ x: UnsafeBufferPointer<point>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nullable_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<point>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:147{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nullable_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nullable_neg(_ x: UnsafeBufferPointer<point>?, _ size: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nullable_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne(_ x: Span<Cell<point>>) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_compound(_ x: Span<Cell<point>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_compound_half_shared(_ x: Span<Cell<point>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_neg(_ x: Span<Cell<point>>, _ size: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { Span<Swift::Cell<point>>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nonnull(_ x: Span<Cell<point>>) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nonnull(_ x: UnsafePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nonnull_compound(_ x: Span<Cell<point>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nonnull_compound(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nonnull_compound_half_shared(_ x: Span<Cell<point>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:139{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nonnull_neg(_ x: Span<Cell<point>>, _ size: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nonnull_neg(_ x: UnsafePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nullable(_ x: Span<Cell<point>>?) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nullable(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<point>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nullable_compound(_ x: Span<Cell<point>>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nullable_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<point>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nullable_compound_half_shared(_ x: Span<Cell<point>>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<point>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nullable_neg(_ x: Span<Cell<point>>?, _ size: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nullable_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::Cell<point>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::Cell<point>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
// expected-note@+1 27{{expanded from macro '__counted_by_or_null'}}
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))
#define __noescape __attribute__((noescape))
#define __sized_by(x) __attribute__((__sized_by__(x)))

// UnsafeBufferPointer variants (__counted_by without __noescape):
void cb_int_const(const int *__counted_by(len) x, int len);
void cb_int_const_nonnull(const int * _Nonnull __counted_by(len) x, int len);
void cb_int_const_nullable(const int * _Nullable __counted_by(len) x, int len);

// Span of cells variants (__counted_by with __noescape):
void cb_int_const_ne(const int *__counted_by(len) __noescape x, int len);
void cb_int_const_ne_nonnull(const int * _Nonnull __counted_by(len) __noescape x, int len);
void cb_int_const_ne_nullable(const int * _Nullable __counted_by(len) __noescape x, int len);

// UnsafeBufferPointer variants (__counted_by_or_null without __noescape):
void cbon_int_const(const int *__counted_by_or_null(len) x, int len);
void cbon_int_const_nullable(const int * _Nullable __counted_by_or_null(len) x, int len);
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull(const int * _Nonnull __counted_by_or_null(len) x, int len);

// Span of cells variants (__counted_by_or_null with __noescape):
void cbon_int_const_ne(const int *__counted_by_or_null(len) __noescape x, int len);
void cbon_int_const_ne_nullable(const int * _Nullable __counted_by_or_null(len) __noescape x, int len);
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull(const int * _Nonnull __counted_by_or_null(len) __noescape x, int len);

const char * _Nonnull cb_int_const_ne_nonnull_result_nonnull(const int * _Nonnull __counted_by(len) __noescape x, int len);
const char * _Nullable cb_int_const_ne_nonnull_result_nullable(const int * _Nonnull __counted_by(len) __noescape x, int len);

// A function that is explicitly `@unsafe` in Swift must be called with `unsafe`
// even though its only argument is a `Span`.
void cb_int_const_ne_nonnull_impl_explicit_unsafe(const int * _Nonnull __counted_by(len) __noescape x, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
const char * _Nonnull cbon_int_const_ne_nonnull_result_nonnull(const int * _Nonnull __counted_by_or_null(len) __noescape x, int len);
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
const char * _Nullable cbon_int_const_ne_nonnull_result_nullable(const int * _Nonnull __counted_by_or_null(len) __noescape x, int len);
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_impl_explicit_unsafe(const int * _Nonnull __counted_by_or_null(len) __noescape x, int len);

// Every other combination of attribute, pointee, __noescape, nullability and
// count shape:
struct point { int x; int y; };

void cb_int_const_compound(const int *__counted_by(size * len) x, int size, int len);

void cb_int_const_compound_half_shared(const int *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_int_const_neg(const int *__counted_by(-size) x, int size);

void cb_int_const_nonnull_compound(const int * _Nonnull __counted_by(size * len) x, int size, int len);

void cb_int_const_nonnull_compound_half_shared(const int * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_int_const_nonnull_neg(const int * _Nonnull __counted_by(-size) x, int size);

void cb_int_const_nullable_compound(const int * _Nullable __counted_by(size * len) x, int size, int len);

void cb_int_const_nullable_compound_half_shared(const int * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_int_const_nullable_neg(const int * _Nullable __counted_by(-size) x, int size);

void cb_int_const_ne_compound(const int *__counted_by(size * len) __noescape x, int size, int len);

void cb_int_const_ne_compound_half_shared(const int *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_int_const_ne_neg(const int *__counted_by(-size) __noescape x, int size);

void cb_int_const_ne_nonnull_compound(const int * _Nonnull __counted_by(size * len) __noescape x, int size, int len);

void cb_int_const_ne_nonnull_compound_half_shared(const int * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_int_const_ne_nonnull_neg(const int * _Nonnull __counted_by(-size) __noescape x, int size);

void cb_int_const_ne_nullable_compound(const int * _Nullable __counted_by(size * len) __noescape x, int size, int len);

void cb_int_const_ne_nullable_compound_half_shared(const int * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_int_const_ne_nullable_neg(const int * _Nullable __counted_by(-size) __noescape x, int size);

void cb_byte_const(const unsigned char *__counted_by(len) x, int len);

void cb_byte_const_compound(const unsigned char *__counted_by(size * len) x, int size, int len);

void cb_byte_const_compound_half_shared(const unsigned char *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_byte_const_neg(const unsigned char *__counted_by(-size) x, int size);

void cb_byte_const_nonnull(const unsigned char * _Nonnull __counted_by(len) x, int len);

void cb_byte_const_nonnull_compound(const unsigned char * _Nonnull __counted_by(size * len) x, int size, int len);

void cb_byte_const_nonnull_compound_half_shared(const unsigned char * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_byte_const_nonnull_neg(const unsigned char * _Nonnull __counted_by(-size) x, int size);

void cb_byte_const_nullable(const unsigned char * _Nullable __counted_by(len) x, int len);

void cb_byte_const_nullable_compound(const unsigned char * _Nullable __counted_by(size * len) x, int size, int len);

void cb_byte_const_nullable_compound_half_shared(const unsigned char * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_byte_const_nullable_neg(const unsigned char * _Nullable __counted_by(-size) x, int size);

void cb_byte_const_ne(const unsigned char *__counted_by(len) __noescape x, int len);

void cb_byte_const_ne_compound(const unsigned char *__counted_by(size * len) __noescape x, int size, int len);

void cb_byte_const_ne_compound_half_shared(const unsigned char *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_byte_const_ne_neg(const unsigned char *__counted_by(-size) __noescape x, int size);

void cb_byte_const_ne_nonnull(const unsigned char * _Nonnull __counted_by(len) __noescape x, int len);

void cb_byte_const_ne_nonnull_compound(const unsigned char * _Nonnull __counted_by(size * len) __noescape x, int size, int len);

void cb_byte_const_ne_nonnull_compound_half_shared(const unsigned char * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_byte_const_ne_nonnull_neg(const unsigned char * _Nonnull __counted_by(-size) __noescape x, int size);

void cb_byte_const_ne_nullable(const unsigned char * _Nullable __counted_by(len) __noescape x, int len);

void cb_byte_const_ne_nullable_compound(const unsigned char * _Nullable __counted_by(size * len) __noescape x, int size, int len);

void cb_byte_const_ne_nullable_compound_half_shared(const unsigned char * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_byte_const_ne_nullable_neg(const unsigned char * _Nullable __counted_by(-size) __noescape x, int size);

void cb_struct_const(const struct point *__counted_by(len) x, int len);

void cb_struct_const_compound(const struct point *__counted_by(size * len) x, int size, int len);

void cb_struct_const_compound_half_shared(const struct point *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_struct_const_neg(const struct point *__counted_by(-size) x, int size);

void cb_struct_const_nonnull(const struct point * _Nonnull __counted_by(len) x, int len);

void cb_struct_const_nonnull_compound(const struct point * _Nonnull __counted_by(size * len) x, int size, int len);

void cb_struct_const_nonnull_compound_half_shared(const struct point * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_struct_const_nonnull_neg(const struct point * _Nonnull __counted_by(-size) x, int size);

void cb_struct_const_nullable(const struct point * _Nullable __counted_by(len) x, int len);

void cb_struct_const_nullable_compound(const struct point * _Nullable __counted_by(size * len) x, int size, int len);

void cb_struct_const_nullable_compound_half_shared(const struct point * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_struct_const_nullable_neg(const struct point * _Nullable __counted_by(-size) x, int size);

void cb_struct_const_ne(const struct point *__counted_by(len) __noescape x, int len);

void cb_struct_const_ne_compound(const struct point *__counted_by(size * len) __noescape x, int size, int len);

void cb_struct_const_ne_compound_half_shared(const struct point *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_struct_const_ne_neg(const struct point *__counted_by(-size) __noescape x, int size);

void cb_struct_const_ne_nonnull(const struct point * _Nonnull __counted_by(len) __noescape x, int len);

void cb_struct_const_ne_nonnull_compound(const struct point * _Nonnull __counted_by(size * len) __noescape x, int size, int len);

void cb_struct_const_ne_nonnull_compound_half_shared(const struct point * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_struct_const_ne_nonnull_neg(const struct point * _Nonnull __counted_by(-size) __noescape x, int size);

void cb_struct_const_ne_nullable(const struct point * _Nullable __counted_by(len) __noescape x, int len);

void cb_struct_const_ne_nullable_compound(const struct point * _Nullable __counted_by(size * len) __noescape x, int size, int len);

void cb_struct_const_ne_nullable_compound_half_shared(const struct point * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_struct_const_ne_nullable_neg(const struct point * _Nullable __counted_by(-size) __noescape x, int size);

void cbon_int_const_compound(const int *__counted_by_or_null(size * len) x, int size, int len);

void cbon_int_const_compound_half_shared(const int *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_int_const_neg(const int *__counted_by_or_null(-size) x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_compound(const int * _Nonnull __counted_by_or_null(size * len) x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_compound_half_shared(const int * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_neg(const int * _Nonnull __counted_by_or_null(-size) x, int size);

void cbon_int_const_nullable_compound(const int * _Nullable __counted_by_or_null(size * len) x, int size, int len);

void cbon_int_const_nullable_compound_half_shared(const int * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_int_const_nullable_neg(const int * _Nullable __counted_by_or_null(-size) x, int size);

void cbon_int_const_ne_compound(const int *__counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_int_const_ne_compound_half_shared(const int *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_int_const_ne_neg(const int *__counted_by_or_null(-size) __noescape x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_compound(const int * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_compound_half_shared(const int * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_neg(const int * _Nonnull __counted_by_or_null(-size) __noescape x, int size);

void cbon_int_const_ne_nullable_compound(const int * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_int_const_ne_nullable_compound_half_shared(const int * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_int_const_ne_nullable_neg(const int * _Nullable __counted_by_or_null(-size) __noescape x, int size);

void cbon_byte_const(const unsigned char *__counted_by_or_null(len) x, int len);

void cbon_byte_const_compound(const unsigned char *__counted_by_or_null(size * len) x, int size, int len);

void cbon_byte_const_compound_half_shared(const unsigned char *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_byte_const_neg(const unsigned char *__counted_by_or_null(-size) x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_nonnull(const unsigned char * _Nonnull __counted_by_or_null(len) x, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_nonnull_compound(const unsigned char * _Nonnull __counted_by_or_null(size * len) x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_nonnull_compound_half_shared(const unsigned char * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_nonnull_neg(const unsigned char * _Nonnull __counted_by_or_null(-size) x, int size);

void cbon_byte_const_nullable(const unsigned char * _Nullable __counted_by_or_null(len) x, int len);

void cbon_byte_const_nullable_compound(const unsigned char * _Nullable __counted_by_or_null(size * len) x, int size, int len);

void cbon_byte_const_nullable_compound_half_shared(const unsigned char * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_byte_const_nullable_neg(const unsigned char * _Nullable __counted_by_or_null(-size) x, int size);

void cbon_byte_const_ne(const unsigned char *__counted_by_or_null(len) __noescape x, int len);

void cbon_byte_const_ne_compound(const unsigned char *__counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_byte_const_ne_compound_half_shared(const unsigned char *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_byte_const_ne_neg(const unsigned char *__counted_by_or_null(-size) __noescape x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_ne_nonnull(const unsigned char * _Nonnull __counted_by_or_null(len) __noescape x, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_ne_nonnull_compound(const unsigned char * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_ne_nonnull_compound_half_shared(const unsigned char * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_ne_nonnull_neg(const unsigned char * _Nonnull __counted_by_or_null(-size) __noescape x, int size);

void cbon_byte_const_ne_nullable(const unsigned char * _Nullable __counted_by_or_null(len) __noescape x, int len);

void cbon_byte_const_ne_nullable_compound(const unsigned char * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_byte_const_ne_nullable_compound_half_shared(const unsigned char * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_byte_const_ne_nullable_neg(const unsigned char * _Nullable __counted_by_or_null(-size) __noescape x, int size);

void cbon_struct_const(const struct point *__counted_by_or_null(len) x, int len);

void cbon_struct_const_compound(const struct point *__counted_by_or_null(size * len) x, int size, int len);

void cbon_struct_const_compound_half_shared(const struct point *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_struct_const_neg(const struct point *__counted_by_or_null(-size) x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_nonnull(const struct point * _Nonnull __counted_by_or_null(len) x, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_nonnull_compound(const struct point * _Nonnull __counted_by_or_null(size * len) x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_nonnull_compound_half_shared(const struct point * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_nonnull_neg(const struct point * _Nonnull __counted_by_or_null(-size) x, int size);

void cbon_struct_const_nullable(const struct point * _Nullable __counted_by_or_null(len) x, int len);

void cbon_struct_const_nullable_compound(const struct point * _Nullable __counted_by_or_null(size * len) x, int size, int len);

void cbon_struct_const_nullable_compound_half_shared(const struct point * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_struct_const_nullable_neg(const struct point * _Nullable __counted_by_or_null(-size) x, int size);

void cbon_struct_const_ne(const struct point *__counted_by_or_null(len) __noescape x, int len);

void cbon_struct_const_ne_compound(const struct point *__counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_struct_const_ne_compound_half_shared(const struct point *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_struct_const_ne_neg(const struct point *__counted_by_or_null(-size) __noescape x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_ne_nonnull(const struct point * _Nonnull __counted_by_or_null(len) __noescape x, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_ne_nonnull_compound(const struct point * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_ne_nonnull_compound_half_shared(const struct point * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_ne_nonnull_neg(const struct point * _Nonnull __counted_by_or_null(-size) __noescape x, int size);

void cbon_struct_const_ne_nullable(const struct point * _Nullable __counted_by_or_null(len) __noescape x, int len);

void cbon_struct_const_ne_nullable_compound(const struct point * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_struct_const_ne_nullable_compound_half_shared(const struct point * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_struct_const_ne_nullable_neg(const struct point * _Nullable __counted_by_or_null(-size) __noescape x, int size);

//--- header_diagnostics.swift
// Intentionally empty: see the RUN lines.
