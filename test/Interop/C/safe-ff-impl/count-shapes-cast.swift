// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// The expected expansions spell out the canonical type of `size_t`, which is
// `unsigned long long` on Windows and `unsigned int` on 32-bit targets.
// UNSUPPORTED: OS=windows-msvc
// UNSUPPORTED: PTRSIZE=32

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
// `@c @implementation` functions implementing C functions with a pointer
// parameter whose count is the cast `(size_t)n`, where `n` is an `int`
// parameter.
//
// Each test function is named after its C declaration:
//
//   <attribute>_<pointee>_<mut|const>[_ne][_<nullability>]_cast
//
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`,
//   `sb` for `__sized_by` or `sbon` for `__sized_by_or_null`.
// - <pointee>: `int` with `cb` and `cbon`, `void` with `sb` and `sbon`.
// - `mut` or `const`: the pointee is mutable or `const`.
// - `ne`: the parameter is `__noescape`.
// - <nullability>: `nonnull` for `_Nonnull` or `nullable` for `_Nullable`.
//   Omitted if the nullability is unspecified.

//--- test.swift
@c @implementation
public func cb_int_mut_cast(_ p: UnsafeMutableBufferPointer<CInt>, _ n: CInt) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_cast(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_cast(_ p: UnsafeMutableBufferPointer<CInt>, _ n: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_cast(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_cast(_ p: UnsafeMutableBufferPointer<CInt>, _ n: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_cast(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_cast(_ p: inout MutableSpan<CInt>, _ n: CInt) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_cast(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_cast(&_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_cast(_ p: inout MutableSpan<CInt>, _ n: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_cast(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_mut_ne_nonnull_cast(&_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_cast(_ p: inout MutableSpan<CInt>, _ n: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_cast(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_nullable_cast(&_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_cast(_ p: UnsafeBufferPointer<CInt>, _ n: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_cast(_ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_cast(_ p: UnsafeBufferPointer<CInt>, _ n: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_cast(_ p: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_cast(_ p: UnsafeBufferPointer<CInt>, _ n: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_cast(_ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_cast(_ p: Span<CInt>, _ n: CInt) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_cast(_ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_cast(_ p: Span<CInt>, _ n: CInt) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_cast(_ p: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_const_ne_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_cast(_ p: Span<CInt>, _ n: CInt) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_cast(_ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_nullable_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_cast(_ p: UnsafeMutableBufferPointer<CInt>, _ n: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_cast(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_cast(_ p: UnsafeMutableBufferPointer<CInt>, _ n: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_cast(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_cast(_ p: UnsafeMutableBufferPointer<CInt>?, _ n: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_cast(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_cast(_ p: inout MutableSpan<CInt>, _ n: CInt) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_cast(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_cast(&_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_cast(_ p: inout MutableSpan<CInt>, _ n: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_cast(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nonnull_cast(&_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_cast(_ p: inout MutableSpan<CInt>?, _ n: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_cast(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nullable_cast(&_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_cast(_ p: UnsafeBufferPointer<CInt>, _ n: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_cast(_ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_cast(_ p: UnsafeBufferPointer<CInt>, _ n: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_cast(_ p: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_cast(_ p: UnsafeBufferPointer<CInt>?, _ n: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_cast(_ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_cast(_ p: Span<CInt>, _ n: CInt) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_cast(_ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_cast(_ p: Span<CInt>, _ n: CInt) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_cast(_ p: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_cast(_ p: Span<CInt>?, _ n: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_cast(_ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nullable_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_cast(_ p: UnsafeMutableRawBufferPointer, _ n: CInt) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_cast(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_cast(_ p: UnsafeMutableRawBufferPointer, _ n: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_cast(_ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_cast(_ p: UnsafeMutableRawBufferPointer, _ n: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_cast(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_nullable_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_cast(_ p: inout MutableRawSpan, _ n: CInt) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_cast(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_cast(&_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_cast(_ p: inout MutableRawSpan, _ n: CInt) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_cast(_ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_mut_ne_nonnull_cast(&_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_cast(_ p: inout MutableRawSpan, _ n: CInt) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_cast(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_nullable_cast(&_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_cast(_ p: UnsafeRawBufferPointer, _ n: CInt) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_cast(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_cast(_ p: UnsafeRawBufferPointer, _ n: CInt) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_cast(_ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_cast(_ p: UnsafeRawBufferPointer, _ n: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_cast(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_nullable_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_cast(_ p: RawSpan, _ n: CInt) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_cast(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_cast(_ p: RawSpan, _ n: CInt) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_cast(_ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_const_ne_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_cast(_ p: RawSpan, _ n: CInt) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_cast(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_nullable_cast(_safeArg0, n)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_cast(_ p: UnsafeMutableRawBufferPointer, _ n: CInt) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_cast(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_cast(_ p: UnsafeMutableRawBufferPointer, _ n: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_cast(_ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_cast(_ p: UnsafeMutableRawBufferPointer?, _ n: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_cast(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nullable_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_cast(_ p: inout MutableRawSpan, _ n: CInt) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_cast(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_cast(&_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_cast(_ p: inout MutableRawSpan, _ n: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_cast(_ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nonnull_cast(&_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_cast(_ p: inout MutableRawSpan?, _ n: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_cast(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nullable_cast(&_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_cast(_ p: UnsafeRawBufferPointer, _ n: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_cast(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_cast(_ p: UnsafeRawBufferPointer, _ n: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_cast(_ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_cast(_ p: UnsafeRawBufferPointer?, _ n: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_cast(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nullable_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_cast(_ p: RawSpan, _ n: CInt) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_cast(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_cast(_ p: RawSpan, _ n: CInt) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_cast(_ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CUnsignedLong(truncatingIfNeeded: n))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nonnull_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_cast(_ p: RawSpan?, _ n: CInt) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_cast(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CUnsignedLong(truncatingIfNeeded: n)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nullable_cast(_safeArg0, n)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

//--- test.h
#include <stddef.h>

#define __counted_by(x) __attribute__((__counted_by__(x)))
// expected-note@+1 4{{expanded from macro '__counted_by_or_null'}}
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))
#define __sized_by(x) __attribute__((__sized_by__(x)))
// expected-note@+1 4{{expanded from macro '__sized_by_or_null'}}
#define __sized_by_or_null(x) __attribute__((__sized_by_or_null__(x)))
#define __noescape __attribute__((noescape))

void cb_int_mut_cast(int * __counted_by((size_t)n) p, int n);

void cb_int_mut_nonnull_cast(int * _Nonnull __counted_by((size_t)n) p, int n);

void cb_int_mut_nullable_cast(int * _Nullable __counted_by((size_t)n) p, int n);

void cb_int_mut_ne_cast(int * __counted_by((size_t)n) __noescape p, int n);

void cb_int_mut_ne_nonnull_cast(int * _Nonnull __counted_by((size_t)n) __noescape p, int n);

void cb_int_mut_ne_nullable_cast(int * _Nullable __counted_by((size_t)n) __noescape p, int n);

void cb_int_const_cast(const int * __counted_by((size_t)n) p, int n);

void cb_int_const_nonnull_cast(const int * _Nonnull __counted_by((size_t)n) p, int n);

void cb_int_const_nullable_cast(const int * _Nullable __counted_by((size_t)n) p, int n);

void cb_int_const_ne_cast(const int * __counted_by((size_t)n) __noescape p, int n);

void cb_int_const_ne_nonnull_cast(const int * _Nonnull __counted_by((size_t)n) __noescape p, int n);

void cb_int_const_ne_nullable_cast(const int * _Nullable __counted_by((size_t)n) __noescape p, int n);

void cbon_int_mut_cast(int * __counted_by_or_null((size_t)n) p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_cast(int * _Nonnull __counted_by_or_null((size_t)n) p, int n);

void cbon_int_mut_nullable_cast(int * _Nullable __counted_by_or_null((size_t)n) p, int n);

void cbon_int_mut_ne_cast(int * __counted_by_or_null((size_t)n) __noescape p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_cast(int * _Nonnull __counted_by_or_null((size_t)n) __noescape p, int n);

void cbon_int_mut_ne_nullable_cast(int * _Nullable __counted_by_or_null((size_t)n) __noescape p, int n);

void cbon_int_const_cast(const int * __counted_by_or_null((size_t)n) p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_cast(const int * _Nonnull __counted_by_or_null((size_t)n) p, int n);

void cbon_int_const_nullable_cast(const int * _Nullable __counted_by_or_null((size_t)n) p, int n);

void cbon_int_const_ne_cast(const int * __counted_by_or_null((size_t)n) __noescape p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_cast(const int * _Nonnull __counted_by_or_null((size_t)n) __noescape p, int n);

void cbon_int_const_ne_nullable_cast(const int * _Nullable __counted_by_or_null((size_t)n) __noescape p, int n);

void sb_void_mut_cast(void * __sized_by((size_t)n) p, int n);

void sb_void_mut_nonnull_cast(void * _Nonnull __sized_by((size_t)n) p, int n);

void sb_void_mut_nullable_cast(void * _Nullable __sized_by((size_t)n) p, int n);

void sb_void_mut_ne_cast(void * __sized_by((size_t)n) __noescape p, int n);

void sb_void_mut_ne_nonnull_cast(void * _Nonnull __sized_by((size_t)n) __noescape p, int n);

void sb_void_mut_ne_nullable_cast(void * _Nullable __sized_by((size_t)n) __noescape p, int n);

void sb_void_const_cast(const void * __sized_by((size_t)n) p, int n);

void sb_void_const_nonnull_cast(const void * _Nonnull __sized_by((size_t)n) p, int n);

void sb_void_const_nullable_cast(const void * _Nullable __sized_by((size_t)n) p, int n);

void sb_void_const_ne_cast(const void * __sized_by((size_t)n) __noescape p, int n);

void sb_void_const_ne_nonnull_cast(const void * _Nonnull __sized_by((size_t)n) __noescape p, int n);

void sb_void_const_ne_nullable_cast(const void * _Nullable __sized_by((size_t)n) __noescape p, int n);

void sbon_void_mut_cast(void * __sized_by_or_null((size_t)n) p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_cast(void * _Nonnull __sized_by_or_null((size_t)n) p, int n);

void sbon_void_mut_nullable_cast(void * _Nullable __sized_by_or_null((size_t)n) p, int n);

void sbon_void_mut_ne_cast(void * __sized_by_or_null((size_t)n) __noescape p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_cast(void * _Nonnull __sized_by_or_null((size_t)n) __noescape p, int n);

void sbon_void_mut_ne_nullable_cast(void * _Nullable __sized_by_or_null((size_t)n) __noescape p, int n);

void sbon_void_const_cast(const void * __sized_by_or_null((size_t)n) p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_cast(const void * _Nonnull __sized_by_or_null((size_t)n) p, int n);

void sbon_void_const_nullable_cast(const void * _Nullable __sized_by_or_null((size_t)n) p, int n);

void sbon_void_const_ne_cast(const void * __sized_by_or_null((size_t)n) __noescape p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_cast(const void * _Nonnull __sized_by_or_null((size_t)n) __noescape p, int n);

void sbon_void_const_ne_nullable_cast(const void * _Nullable __sized_by_or_null((size_t)n) __noescape p, int n);

//--- header_diagnostics.swift
// Intentionally empty: see the RUN lines.
