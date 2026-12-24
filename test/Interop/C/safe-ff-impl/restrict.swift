// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// Check the implementations and their generated peers. The diagnostics in
// test.h, which include remarks for the SafeFFCall wrappers of the C
// declarations, are ignored here.
// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-ignore-unrelated -enable-experimental-feature SafeForeignFunctionImpl

// Check the diagnostics in test.h. header_diagnostics.swift uses none of the C
// functions, so no wrapper is expanded.
// RUN: %target-verify-safe-ff-impl %t/header_diagnostics.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

// Checks the expansion of the `_AddSafeFFImplPeer` macro for
// `@c @implementation` functions implementing C functions with a `restrict`
// pointer parameter that is `__noescape`. A C caller must not alias such a
// pointer, so the safe `@c @implementation` takes it as a `Span` or an
// `inout MutableSpan` instead of a span of cells. sized-by.swift has the
// `__sized_by` variants.
//
// Each test function is named after its C declaration:
//
//   <attribute>_int_<mut|const>_ne_restrict[_<nullability>]
//
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`.
// - `mut` or `const`: the pointee is mutable or `const`.
// - <nullability>: `nonnull` for `_Nonnull` or `nullable` for `_Nullable`.
//   Omitted if the nullability is unspecified.
//
// `cb_int_mut_restrict` has no `__noescape`, so its `restrict` changes nothing.

//--- test.swift
@c @implementation
public func cb_int_const_ne_restrict(_ x: Span<CInt>) {}
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_restrict(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_restrict(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_restrict_nonnull(_ x: Span<CInt>) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_restrict_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_const_ne_restrict_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_restrict_nullable(_ x: Span<CInt>?) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_restrict_nullable(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_restrict_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_restrict(_ x: inout MutableSpan<CInt>) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_restrict(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_restrict(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_restrict_nonnull(_ x: inout MutableSpan<CInt>) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_restrict_nonnull(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_mut_ne_restrict_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_restrict_nullable(_ x: inout MutableSpan<CInt>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_restrict_nullable(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_restrict_nullable(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_restrict_nullable(_ x: inout MutableSpan<CInt>?) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_restrict_nullable(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_restrict_nullable(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_restrict(_ x: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_restrict(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_restrict(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))
#define __noescape __attribute__((noescape))

void cb_int_const_ne_restrict(const int *__restrict__ __counted_by(len) __noescape x, int len);

void cb_int_const_ne_restrict_nonnull(const int *__restrict__ _Nonnull __counted_by(len) __noescape x, int len);

void cbon_int_const_ne_restrict_nullable(const int *__restrict__ _Nullable __counted_by_or_null(len) __noescape x, int len);

void cb_int_mut_ne_restrict(int *__restrict__ __counted_by(len) __noescape x, int len);

void cb_int_mut_ne_restrict_nonnull(int *__restrict__ _Nonnull __counted_by(len) __noescape x, int len);

void cb_int_mut_ne_restrict_nullable(int *__restrict__ _Nullable __counted_by(len) __noescape x, int len);

void cbon_int_mut_ne_restrict_nullable(int *__restrict__ _Nullable __counted_by_or_null(len) __noescape x, int len);

void cb_int_mut_restrict(int *__restrict__ __counted_by(len) x, int len);

//--- header_diagnostics.swift
// Intentionally empty. See the RUN lines.
