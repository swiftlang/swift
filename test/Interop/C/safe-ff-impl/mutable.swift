// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// Check the implementations and their generated peers. The diagnostics in
// test.h, which might include remarks for the SafeFFCall wrappers of the C
// declarations, are ignored here.
// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-ignore-unrelated \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl

// Check the diagnostics in test.h. header_diagnostics.swift uses none of the C
// functions, so no wrapper is expanded.
// RUN: %target-verify-safe-ff-impl %t/header_diagnostics.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl

// Checks the expansion of the `_AddSafeFFImplPeer` macro for
// `@c @implementation` functions implementing C functions with a
// `__counted_by` or `__counted_by_or_null` pointer parameter whose pointee is
// mutable.
//
// Each test function is named after its C declaration:
//
//   <attribute>_<pointee>_mut[_ne][_<nullability>][_<count>]
//       [_<result>][_impl_explicit_unsafe]
//
// All parts except <result> and `impl_explicit_unsafe` describe the
// `__counted_by` or `__counted_by_or_null` parameter.
//
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`.
// - <pointee>: `int`, `byte` (`unsigned char`) or `struct` (`struct point`).
// - `mut`: the pointee is mutable.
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
// Span of mutable cells (__counted_by + __noescape, mutable pointer)
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_mut_ne(_ x: Span<MutableCell<CInt>>) {}
// expected-expansion@-1:59{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull(_ x: Span<MutableCell<CInt>>) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_mut_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable(_ x: Span<MutableCell<CInt>>) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Span of mutable cells + __counted_by_or_null + __noescape
// -----------------------------------------------------------------------
@c @implementation
public func cbon_int_mut_ne(_ x: Span<MutableCell<CInt>>) {}
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable(_ x: Span<MutableCell<CInt>>?) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<CInt>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull(_ x: Span<MutableCell<CInt>>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// UnsafeMutableBufferPointer (__counted_by, no __noescape)
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_mut(_ x: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull(_ x: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable(_ x: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable(_ x: UnsafeMutableBufferPointer<CInt>?) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Implementations with safe parameters that the peer must still call with
// `unsafe`, because their result type is unsafe or they're marked `@unsafe`.
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_mut_ne_nonnull_result_nonnull(_ x: Span<MutableCell<CInt>>) -> UnsafePointer<CChar> {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_result_nonnull(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) -> UnsafePointer<CChar> {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return unsafe cb_int_mut_ne_nonnull_result_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_result_nullable(_ x: Span<MutableCell<CInt>>) -> UnsafePointer<CChar>? {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_result_nullable(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) -> UnsafePointer<CChar>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return unsafe cb_int_mut_ne_nonnull_result_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@unsafe @c @implementation
public func cb_int_mut_ne_nonnull_impl_explicit_unsafe(_ x: Span<MutableCell<CInt>>) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_impl_explicit_unsafe(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_ne_nonnull_impl_explicit_unsafe(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_result_nonnull(_ x: Span<MutableCell<CInt>>) -> UnsafePointer<CChar> {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_result_nonnull(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) -> UnsafePointer<CChar> {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return unsafe cbon_int_mut_ne_nonnull_result_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_result_nullable(_ x: Span<MutableCell<CInt>>) -> UnsafePointer<CChar>? {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_result_nullable(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) -> UnsafePointer<CChar>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    return unsafe cbon_int_mut_ne_nonnull_result_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@unsafe @c @implementation
public func cbon_int_mut_ne_nonnull_impl_explicit_unsafe(_ x: Span<MutableCell<CInt>>) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_impl_explicit_unsafe(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_ne_nonnull_impl_explicit_unsafe(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Every other combination of attribute, pointee, __noescape, nullability
// and count shape.
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_mut_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:136{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_compound(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_neg(_ x: UnsafeMutablePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_compound(_ x: Span<MutableCell<CInt>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_compound_half_shared(_ x: Span<MutableCell<CInt>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:130{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_neg(_ x: Span<MutableCell<CInt>>, _ size: CInt) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_compound(_ x: Span<MutableCell<CInt>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_mut_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_compound_half_shared(_ x: Span<MutableCell<CInt>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:138{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_mut_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_neg(_ x: Span<MutableCell<CInt>>, _ size: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_mut_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_compound(_ x: Span<MutableCell<CInt>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_compound_half_shared(_ x: Span<MutableCell<CInt>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:139{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_neg(_ x: Span<MutableCell<CInt>>, _ size: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// A one-byte pointee maps to a typed buffer or span, unlike with `__sized_by`.
@c @implementation
public func cb_byte_mut(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:146{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nonnull(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nonnull(_ x: UnsafeMutablePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nonnull_compound(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:154{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_byte_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nonnull_neg(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nullable(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nullable(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nullable_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:155{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nullable_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne(_ x: Span<MutableCell<CUnsignedChar>>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_compound(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_compound_half_shared(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_mut_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_neg(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nonnull(_ x: Span<MutableCell<CUnsignedChar>>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nonnull(_ x: UnsafeMutablePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_mut_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nonnull_compound(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_mut_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nonnull_compound_half_shared(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_byte_mut_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nonnull_neg(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_mut_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nullable(_ x: Span<MutableCell<CUnsignedChar>>) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nullable(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nullable_compound(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nullable_compound_half_shared(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:149{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_mut_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nullable_neg(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut(_ x: UnsafeMutableBufferPointer<point>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nonnull(_ x: UnsafeMutableBufferPointer<point>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nonnull(_ x: UnsafeMutablePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nonnull_compound(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_struct_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nonnull_neg(_ x: UnsafeMutablePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nullable(_ x: UnsafeMutableBufferPointer<point>) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nullable(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nullable_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:149{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nullable_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne(_ x: Span<MutableCell<point>>) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_compound(_ x: Span<MutableCell<point>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_compound_half_shared(_ x: Span<MutableCell<point>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:134{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_mut_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_neg(_ x: Span<MutableCell<point>>, _ size: CInt) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nonnull(_ x: Span<MutableCell<point>>) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nonnull(_ x: UnsafeMutablePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_mut_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nonnull_compound(_ x: Span<MutableCell<point>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_mut_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nonnull_compound_half_shared(_ x: Span<MutableCell<point>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_struct_mut_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nonnull_neg(_ x: Span<MutableCell<point>>, _ size: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_mut_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nullable(_ x: Span<MutableCell<point>>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nullable(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nullable_compound(_ x: Span<MutableCell<point>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nullable_compound_half_shared(_ x: Span<MutableCell<point>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_mut_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nullable_neg(_ x: Span<MutableCell<point>>, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut(_ x: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:138{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull(_ x: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_compound(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:146{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_neg(_ x: UnsafeMutablePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CInt>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CInt>?, _ size: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_compound(_ x: Span<MutableCell<CInt>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_compound_half_shared(_ x: Span<MutableCell<CInt>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:132{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_neg(_ x: Span<MutableCell<CInt>>, _ size: CInt) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { Span<Swift::MutableCell<CInt>>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_compound(_ x: Span<MutableCell<CInt>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_compound_half_shared(_ x: Span<MutableCell<CInt>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_neg(_ x: Span<MutableCell<CInt>>, _ size: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_compound(_ x: Span<MutableCell<CInt>>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<CInt>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_compound_half_shared(_ x: Span<MutableCell<CInt>>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<CInt>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_neg(_ x: Span<MutableCell<CInt>>?, _ size: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<CInt>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nonnull(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nonnull(_ x: UnsafeMutablePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nonnull_compound(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:156{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nonnull_neg(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nullable(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nullable(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nullable_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:158{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?, _ size: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nullable_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne(_ x: Span<MutableCell<CUnsignedChar>>) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_compound(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_compound_half_shared(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_neg(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { Span<Swift::MutableCell<CUnsignedChar>>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nonnull(_ x: Span<MutableCell<CUnsignedChar>>) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nonnull(_ x: UnsafeMutablePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nonnull_compound(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nonnull_compound_half_shared(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:150{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nonnull_neg(_ x: Span<MutableCell<CUnsignedChar>>, _ size: CInt) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nullable(_ x: Span<MutableCell<CUnsignedChar>>?) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nullable(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<CUnsignedChar>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nullable_compound(_ x: Span<MutableCell<CUnsignedChar>>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<CUnsignedChar>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nullable_compound_half_shared(_ x: Span<MutableCell<CUnsignedChar>>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:152{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<CUnsignedChar>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nullable_neg(_ x: Span<MutableCell<CUnsignedChar>>?, _ size: CInt) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<CUnsignedChar>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<CUnsignedChar>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut(_ x: UnsafeMutableBufferPointer<point>) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nonnull(_ x: UnsafeMutableBufferPointer<point>) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nonnull(_ x: UnsafeMutablePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nonnull_compound(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:150{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nonnull_neg(_ x: UnsafeMutablePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nullable(_ x: UnsafeMutableBufferPointer<point>?) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nullable(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<point>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nullable_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:152{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<point>?, _ size: CInt) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nullable_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne(_ x: Span<MutableCell<point>>) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_compound(_ x: Span<MutableCell<point>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_compound_half_shared(_ x: Span<MutableCell<point>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:136{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_neg(_ x: Span<MutableCell<point>>, _ size: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { Span<Swift::MutableCell<point>>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nonnull(_ x: Span<MutableCell<point>>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nonnull(_ x: UnsafeMutablePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nonnull_compound(_ x: Span<MutableCell<point>>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nonnull_compound_half_shared(_ x: Span<MutableCell<point>>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nonnull_neg(_ x: Span<MutableCell<point>>, _ size: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: UnsafeRawPointer(x).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nullable(_ x: Span<MutableCell<point>>?) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nullable(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<point>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nullable_compound(_ x: Span<MutableCell<point>>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<point>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nullable_compound_half_shared(_ x: Span<MutableCell<point>>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:146{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<point>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nullable_neg(_ x: Span<MutableCell<point>>?, _ size: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<point>>? = if unsafe x != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(x!).assumingMemoryBound(to: Swift::MutableCell<point>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
// expected-note@+1 27{{expanded from macro '__counted_by_or_null'}}
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))
#define __noescape __attribute__((noescape))
#define __sized_by(x) __attribute__((__sized_by__(x)))

// Span of mutable cells variants (__counted_by + __noescape, mutable pointer):
void cb_int_mut_ne(int *__counted_by(len) __noescape x, int len);
void cb_int_mut_ne_nonnull(int * _Nonnull __counted_by(len) __noescape x, int len);
void cb_int_mut_ne_nullable(int * _Nullable __counted_by(len) __noescape x, int len);

// Span of mutable cells + __counted_by_or_null + __noescape:
void cbon_int_mut_ne(int *__counted_by_or_null(len) __noescape x, int len);
void cbon_int_mut_ne_nullable(int * _Nullable __counted_by_or_null(len) __noescape x, int len);
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull(int * _Nonnull __counted_by_or_null(len) __noescape x, int len);

// UnsafeMutableBufferPointer variants (__counted_by, no __noescape):
void cb_int_mut(int *__counted_by(len) x, int len);
void cb_int_mut_nonnull(int * _Nonnull __counted_by(len) x, int len);
void cb_int_mut_nullable(int * _Nullable __counted_by(len) x, int len);

// UnsafeMutableBufferPointer + __counted_by_or_null, _Nullable (no __noescape):
void cbon_int_mut_nullable(int * _Nullable __counted_by_or_null(len) x, int len);

const char * _Nonnull cb_int_mut_ne_nonnull_result_nonnull(int * _Nonnull __counted_by(len) __noescape x, int len);
const char * _Nullable cb_int_mut_ne_nonnull_result_nullable(int * _Nonnull __counted_by(len) __noescape x, int len);
void cb_int_mut_ne_nonnull_impl_explicit_unsafe(int * _Nonnull __counted_by(len) __noescape x, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
const char * _Nonnull cbon_int_mut_ne_nonnull_result_nonnull(int * _Nonnull __counted_by_or_null(len) __noescape x, int len);
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
const char * _Nullable cbon_int_mut_ne_nonnull_result_nullable(int * _Nonnull __counted_by_or_null(len) __noescape x, int len);
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_impl_explicit_unsafe(int * _Nonnull __counted_by_or_null(len) __noescape x, int len);

// Every other combination of attribute, pointee, __noescape, nullability and
// count shape:
struct point { int x; int y; };

void cb_int_mut_compound(int *__counted_by(size * len) x, int size, int len);

void cb_int_mut_compound_half_shared(int *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_int_mut_neg(int *__counted_by(-size) x, int size);

void cb_int_mut_nonnull_compound(int * _Nonnull __counted_by(size * len) x, int size, int len);

void cb_int_mut_nonnull_compound_half_shared(int * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_int_mut_nonnull_neg(int * _Nonnull __counted_by(-size) x, int size);

void cb_int_mut_nullable_compound(int * _Nullable __counted_by(size * len) x, int size, int len);

void cb_int_mut_nullable_compound_half_shared(int * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_int_mut_nullable_neg(int * _Nullable __counted_by(-size) x, int size);

void cb_int_mut_ne_compound(int *__counted_by(size * len) __noescape x, int size, int len);

void cb_int_mut_ne_compound_half_shared(int *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_int_mut_ne_neg(int *__counted_by(-size) __noescape x, int size);

void cb_int_mut_ne_nonnull_compound(int * _Nonnull __counted_by(size * len) __noescape x, int size, int len);

void cb_int_mut_ne_nonnull_compound_half_shared(int * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_int_mut_ne_nonnull_neg(int * _Nonnull __counted_by(-size) __noescape x, int size);

void cb_int_mut_ne_nullable_compound(int * _Nullable __counted_by(size * len) __noescape x, int size, int len);

void cb_int_mut_ne_nullable_compound_half_shared(int * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_int_mut_ne_nullable_neg(int * _Nullable __counted_by(-size) __noescape x, int size);

void cb_byte_mut(unsigned char *__counted_by(len) x, int len);

void cb_byte_mut_compound(unsigned char *__counted_by(size * len) x, int size, int len);

void cb_byte_mut_compound_half_shared(unsigned char *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_byte_mut_neg(unsigned char *__counted_by(-size) x, int size);

void cb_byte_mut_nonnull(unsigned char * _Nonnull __counted_by(len) x, int len);

void cb_byte_mut_nonnull_compound(unsigned char * _Nonnull __counted_by(size * len) x, int size, int len);

void cb_byte_mut_nonnull_compound_half_shared(unsigned char * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_byte_mut_nonnull_neg(unsigned char * _Nonnull __counted_by(-size) x, int size);

void cb_byte_mut_nullable(unsigned char * _Nullable __counted_by(len) x, int len);

void cb_byte_mut_nullable_compound(unsigned char * _Nullable __counted_by(size * len) x, int size, int len);

void cb_byte_mut_nullable_compound_half_shared(unsigned char * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_byte_mut_nullable_neg(unsigned char * _Nullable __counted_by(-size) x, int size);

void cb_byte_mut_ne(unsigned char *__counted_by(len) __noescape x, int len);

void cb_byte_mut_ne_compound(unsigned char *__counted_by(size * len) __noescape x, int size, int len);

void cb_byte_mut_ne_compound_half_shared(unsigned char *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_byte_mut_ne_neg(unsigned char *__counted_by(-size) __noescape x, int size);

void cb_byte_mut_ne_nonnull(unsigned char * _Nonnull __counted_by(len) __noescape x, int len);

void cb_byte_mut_ne_nonnull_compound(unsigned char * _Nonnull __counted_by(size * len) __noescape x, int size, int len);

void cb_byte_mut_ne_nonnull_compound_half_shared(unsigned char * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_byte_mut_ne_nonnull_neg(unsigned char * _Nonnull __counted_by(-size) __noescape x, int size);

void cb_byte_mut_ne_nullable(unsigned char * _Nullable __counted_by(len) __noescape x, int len);

void cb_byte_mut_ne_nullable_compound(unsigned char * _Nullable __counted_by(size * len) __noescape x, int size, int len);

void cb_byte_mut_ne_nullable_compound_half_shared(unsigned char * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_byte_mut_ne_nullable_neg(unsigned char * _Nullable __counted_by(-size) __noescape x, int size);

void cb_struct_mut(struct point *__counted_by(len) x, int len);

void cb_struct_mut_compound(struct point *__counted_by(size * len) x, int size, int len);

void cb_struct_mut_compound_half_shared(struct point *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_struct_mut_neg(struct point *__counted_by(-size) x, int size);

void cb_struct_mut_nonnull(struct point * _Nonnull __counted_by(len) x, int len);

void cb_struct_mut_nonnull_compound(struct point * _Nonnull __counted_by(size * len) x, int size, int len);

void cb_struct_mut_nonnull_compound_half_shared(struct point * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_struct_mut_nonnull_neg(struct point * _Nonnull __counted_by(-size) x, int size);

void cb_struct_mut_nullable(struct point * _Nullable __counted_by(len) x, int len);

void cb_struct_mut_nullable_compound(struct point * _Nullable __counted_by(size * len) x, int size, int len);

void cb_struct_mut_nullable_compound_half_shared(struct point * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);

void cb_struct_mut_nullable_neg(struct point * _Nullable __counted_by(-size) x, int size);

void cb_struct_mut_ne(struct point *__counted_by(len) __noescape x, int len);

void cb_struct_mut_ne_compound(struct point *__counted_by(size * len) __noescape x, int size, int len);

void cb_struct_mut_ne_compound_half_shared(struct point *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_struct_mut_ne_neg(struct point *__counted_by(-size) __noescape x, int size);

void cb_struct_mut_ne_nonnull(struct point * _Nonnull __counted_by(len) __noescape x, int len);

void cb_struct_mut_ne_nonnull_compound(struct point * _Nonnull __counted_by(size * len) __noescape x, int size, int len);

void cb_struct_mut_ne_nonnull_compound_half_shared(struct point * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_struct_mut_ne_nonnull_neg(struct point * _Nonnull __counted_by(-size) __noescape x, int size);

void cb_struct_mut_ne_nullable(struct point * _Nullable __counted_by(len) __noescape x, int len);

void cb_struct_mut_ne_nullable_compound(struct point * _Nullable __counted_by(size * len) __noescape x, int size, int len);

void cb_struct_mut_ne_nullable_compound_half_shared(struct point * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cb_struct_mut_ne_nullable_neg(struct point * _Nullable __counted_by(-size) __noescape x, int size);

void cbon_int_mut(int *__counted_by_or_null(len) x, int len);

void cbon_int_mut_compound(int *__counted_by_or_null(size * len) x, int size, int len);

void cbon_int_mut_compound_half_shared(int *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_int_mut_neg(int *__counted_by_or_null(-size) x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull(int * _Nonnull __counted_by_or_null(len) x, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_compound(int * _Nonnull __counted_by_or_null(size * len) x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_compound_half_shared(int * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_neg(int * _Nonnull __counted_by_or_null(-size) x, int size);

void cbon_int_mut_nullable_compound(int * _Nullable __counted_by_or_null(size * len) x, int size, int len);

void cbon_int_mut_nullable_compound_half_shared(int * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_int_mut_nullable_neg(int * _Nullable __counted_by_or_null(-size) x, int size);

void cbon_int_mut_ne_compound(int *__counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_int_mut_ne_compound_half_shared(int *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_int_mut_ne_neg(int *__counted_by_or_null(-size) __noescape x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_compound(int * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_compound_half_shared(int * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_neg(int * _Nonnull __counted_by_or_null(-size) __noescape x, int size);

void cbon_int_mut_ne_nullable_compound(int * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_int_mut_ne_nullable_compound_half_shared(int * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_int_mut_ne_nullable_neg(int * _Nullable __counted_by_or_null(-size) __noescape x, int size);

void cbon_byte_mut(unsigned char *__counted_by_or_null(len) x, int len);

void cbon_byte_mut_compound(unsigned char *__counted_by_or_null(size * len) x, int size, int len);

void cbon_byte_mut_compound_half_shared(unsigned char *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_byte_mut_neg(unsigned char *__counted_by_or_null(-size) x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_nonnull(unsigned char * _Nonnull __counted_by_or_null(len) x, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_nonnull_compound(unsigned char * _Nonnull __counted_by_or_null(size * len) x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_nonnull_compound_half_shared(unsigned char * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_nonnull_neg(unsigned char * _Nonnull __counted_by_or_null(-size) x, int size);

void cbon_byte_mut_nullable(unsigned char * _Nullable __counted_by_or_null(len) x, int len);

void cbon_byte_mut_nullable_compound(unsigned char * _Nullable __counted_by_or_null(size * len) x, int size, int len);

void cbon_byte_mut_nullable_compound_half_shared(unsigned char * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_byte_mut_nullable_neg(unsigned char * _Nullable __counted_by_or_null(-size) x, int size);

void cbon_byte_mut_ne(unsigned char *__counted_by_or_null(len) __noescape x, int len);

void cbon_byte_mut_ne_compound(unsigned char *__counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_byte_mut_ne_compound_half_shared(unsigned char *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_byte_mut_ne_neg(unsigned char *__counted_by_or_null(-size) __noescape x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_ne_nonnull(unsigned char * _Nonnull __counted_by_or_null(len) __noescape x, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_ne_nonnull_compound(unsigned char * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_ne_nonnull_compound_half_shared(unsigned char * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_ne_nonnull_neg(unsigned char * _Nonnull __counted_by_or_null(-size) __noescape x, int size);

void cbon_byte_mut_ne_nullable(unsigned char * _Nullable __counted_by_or_null(len) __noescape x, int len);

void cbon_byte_mut_ne_nullable_compound(unsigned char * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_byte_mut_ne_nullable_compound_half_shared(unsigned char * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_byte_mut_ne_nullable_neg(unsigned char * _Nullable __counted_by_or_null(-size) __noescape x, int size);

void cbon_struct_mut(struct point *__counted_by_or_null(len) x, int len);

void cbon_struct_mut_compound(struct point *__counted_by_or_null(size * len) x, int size, int len);

void cbon_struct_mut_compound_half_shared(struct point *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_struct_mut_neg(struct point *__counted_by_or_null(-size) x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_nonnull(struct point * _Nonnull __counted_by_or_null(len) x, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_nonnull_compound(struct point * _Nonnull __counted_by_or_null(size * len) x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_nonnull_compound_half_shared(struct point * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_nonnull_neg(struct point * _Nonnull __counted_by_or_null(-size) x, int size);

void cbon_struct_mut_nullable(struct point * _Nullable __counted_by_or_null(len) x, int len);

void cbon_struct_mut_nullable_compound(struct point * _Nullable __counted_by_or_null(size * len) x, int size, int len);

void cbon_struct_mut_nullable_compound_half_shared(struct point * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);

void cbon_struct_mut_nullable_neg(struct point * _Nullable __counted_by_or_null(-size) x, int size);

void cbon_struct_mut_ne(struct point *__counted_by_or_null(len) __noescape x, int len);

void cbon_struct_mut_ne_compound(struct point *__counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_struct_mut_ne_compound_half_shared(struct point *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_struct_mut_ne_neg(struct point *__counted_by_or_null(-size) __noescape x, int size);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_ne_nonnull(struct point * _Nonnull __counted_by_or_null(len) __noescape x, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_ne_nonnull_compound(struct point * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_ne_nonnull_compound_half_shared(struct point * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_ne_nonnull_neg(struct point * _Nonnull __counted_by_or_null(-size) __noescape x, int size);

void cbon_struct_mut_ne_nullable(struct point * _Nullable __counted_by_or_null(len) __noescape x, int len);

void cbon_struct_mut_ne_nullable_compound(struct point * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);

void cbon_struct_mut_ne_nullable_compound_half_shared(struct point * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);

void cbon_struct_mut_ne_nullable_neg(struct point * _Nullable __counted_by_or_null(-size) __noescape x, int size);

//--- header_diagnostics.swift
// Intentionally empty: see the RUN lines.
