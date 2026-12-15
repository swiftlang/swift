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
// `@c @implementation` functions implementing C functions with a pointer
// parameter that has a typedef type or pointee, or other parameters around
// it.
//
// Each test function is named after its C declaration:
//
//   <attribute>_<pointee>_<mut|const>[_ne][_<nullability>][_<shape>]
//
// All parts except <shape> describe the first pointer parameter, `p` or `a`.
//
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`,
//   `sb` for `__sized_by` or `sbon` for `__sized_by_or_null`.
// - <pointee>: with `cb` and `cbon`, `int`, `myint` (a typedef of `int`),
//   `myconstint` (a typedef of `const int`) or `myintptr` (the parameter's
//   type is `myintptr`, a typedef of `int *`); with `sb` and `sbon`, `void`
//   or `mybyte` (a typedef of `unsigned char`).
// - `mut` or `const`: the pointee is mutable or `const`.
// - `ne`: the parameter is `__noescape`.
// - <nullability>: `nonnull` for `_Nonnull` or `nullable` for `_Nullable`.
//   Omitted if the nullability is unspecified.
// - <shape>: the parameters. Omitted for `p` followed by its count `int n`.
//   - `count_first`: `int n` comes before `p`;
//   - `ptr_first`: an unannotated `int *out`, then `p`, then `int n`;
//   - `reversed`: `a` and `b`, with the same attribute, pointee, `const`,
//     `__noescape` and nullability, then `int n, int m`. `a` is bounded by
//     `m` and `b` by `n`;
//   - `with_const`: `p`, then `q`, which is like `p` but with a `const`
//     pointee, then `int n`, which bounds both;
//   - `plain_ptr`: `p`, `int n`, then an unannotated `int *out`;
//   - `noescape_ptr`: `p`, `int n`, then an unannotated
//     `const int * __noescape q`.

//--- test.swift
@c @implementation
public func cb_int_mut_count_first(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_reversed(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_reversed(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutablePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_with_const(_ p: UnsafeMutableBufferPointer<CInt>, _ q: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_with_const(_ p: UnsafeMutablePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe q != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: q, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_plain_ptr(_ p: UnsafeMutableBufferPointer<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_plain_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_noescape_ptr(_ p: UnsafeMutableBufferPointer<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_noescape_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_count_first(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_reversed(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_reversed(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutablePointer<CInt>, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cb_int_mut_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_with_const(_ p: UnsafeMutableBufferPointer<CInt>, _ q: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_with_const(_ p: UnsafeMutablePointer<CInt>, _ q: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: q, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cb_int_mut_nonnull_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_plain_ptr(_ p: UnsafeMutableBufferPointer<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_plain_ptr(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_noescape_ptr(_ p: UnsafeMutableBufferPointer<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_noescape_ptr(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_count_first(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_reversed(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:122{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_reversed(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutablePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_with_const(_ p: UnsafeMutableBufferPointer<CInt>, _ q: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_with_const(_ p: UnsafeMutablePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe q != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: q, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_nullable_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_plain_ptr(_ p: UnsafeMutableBufferPointer<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_plain_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_noescape_ptr(_ p: UnsafeMutableBufferPointer<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_noescape_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_count_first(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_count_first(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_ne_ptr_first(out, &_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_reversed(_ a: inout MutableSpan<CInt>, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_reversed(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutablePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { MutableSpan<CInt>() }|}}
//   expected-remark@11{{macro content: |    cb_int_mut_ne_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_with_const(_ p: inout MutableSpan<CInt>, _ q: Span<CInt>) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_with_const(_ p: UnsafeMutablePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe q != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@11{{macro content: |    cb_int_mut_ne_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_plain_ptr(_ p: inout MutableSpan<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_plain_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_ne_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_noescape_ptr(_ p: inout MutableSpan<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_noescape_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_ne_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_count_first(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_mut_ne_nonnull_count_first(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_ne_nonnull_ptr_first(out, &_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_reversed(_ a: inout MutableSpan<CInt>, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_reversed(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutablePointer<CInt>, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableSpan(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    cb_int_mut_ne_nonnull_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_with_const(_ p: inout MutableSpan<CInt>, _ q: Span<CInt>) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_with_const(_ p: UnsafeMutablePointer<CInt>, _ q: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: q, count: _count1)|}}
//   expected-remark@9{{macro content: |    cb_int_mut_ne_nonnull_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_plain_ptr(_ p: inout MutableSpan<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_plain_ptr(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_ne_nonnull_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_noescape_ptr(_ p: inout MutableSpan<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_noescape_ptr(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_ne_nonnull_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_count_first(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_nullable_count_first(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_ne_nullable_ptr_first(out, &_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_reversed(_ a: inout MutableSpan<CInt>, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_reversed(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutablePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { MutableSpan<CInt>() }|}}
//   expected-remark@11{{macro content: |    cb_int_mut_ne_nullable_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_with_const(_ p: inout MutableSpan<CInt>, _ q: Span<CInt>) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_with_const(_ p: UnsafeMutablePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe q != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@11{{macro content: |    cb_int_mut_ne_nullable_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_plain_ptr(_ p: inout MutableSpan<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_plain_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_ne_nullable_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_noescape_ptr(_ p: inout MutableSpan<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_noescape_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_ne_nullable_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_count_first(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_count_first(_ n: CInt, _ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_reversed(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_reversed(_ a: UnsafePointer<CInt>?, _ b: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_plain_ptr(_ p: UnsafeBufferPointer<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_plain_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_noescape_ptr(_ p: UnsafeBufferPointer<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_noescape_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_count_first(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_count_first(_ n: CInt, _ p: UnsafePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_reversed(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_reversed(_ a: UnsafePointer<CInt>, _ b: UnsafePointer<CInt>, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cb_int_const_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_plain_ptr(_ p: UnsafeBufferPointer<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_plain_ptr(_ p: UnsafePointer<CInt>, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_noescape_ptr(_ p: UnsafeBufferPointer<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_noescape_ptr(_ p: UnsafePointer<CInt>, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_count_first(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_count_first(_ n: CInt, _ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_reversed(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_reversed(_ a: UnsafePointer<CInt>?, _ b: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_plain_ptr(_ p: UnsafeBufferPointer<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_plain_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_noescape_ptr(_ p: UnsafeBufferPointer<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_noescape_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_count_first(_ p: Span<CInt>) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_count_first(_ n: CInt, _ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: Span<CInt>) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_ne_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_reversed(_ a: Span<CInt>, _ b: Span<CInt>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_reversed(_ a: UnsafePointer<CInt>?, _ b: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@11{{macro content: |    cb_int_const_ne_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_plain_ptr(_ p: Span<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_plain_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_ne_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_noescape_ptr(_ p: Span<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_noescape_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_ne_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_count_first(_ p: Span<CInt>) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_count_first(_ n: CInt, _ p: UnsafePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_const_ne_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: Span<CInt>) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_ne_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_reversed(_ a: Span<CInt>, _ b: Span<CInt>) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_reversed(_ a: UnsafePointer<CInt>, _ b: UnsafePointer<CInt>, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    cb_int_const_ne_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_plain_ptr(_ p: Span<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_plain_ptr(_ p: UnsafePointer<CInt>, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_ne_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_noescape_ptr(_ p: Span<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_noescape_ptr(_ p: UnsafePointer<CInt>, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_ne_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_count_first(_ p: Span<CInt>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_count_first(_ n: CInt, _ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_nullable_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: Span<CInt>) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_ne_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_reversed(_ a: Span<CInt>, _ b: Span<CInt>) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_reversed(_ a: UnsafePointer<CInt>?, _ b: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@11{{macro content: |    cb_int_const_ne_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_plain_ptr(_ p: Span<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_plain_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_ne_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_noescape_ptr(_ p: Span<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_noescape_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_ne_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_mut(_ p: UnsafeMutableBufferPointer<myint>) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_mut(_ p: UnsafeMutablePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_myint_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_mut_nonnull(_ p: UnsafeMutableBufferPointer<myint>) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_mut_nonnull(_ p: UnsafeMutablePointer<myint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_myint_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_mut_nullable(_ p: UnsafeMutableBufferPointer<myint>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_mut_nullable(_ p: UnsafeMutablePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_myint_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_mut_ne(_ p: inout MutableSpan<myint>) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_mut_ne(_ p: UnsafeMutablePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<myint>() }|}}
//   expected-remark@7{{macro content: |    cb_myint_mut_ne(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_mut_ne_nonnull(_ p: inout MutableSpan<myint>) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_mut_ne_nonnull(_ p: UnsafeMutablePointer<myint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_myint_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_mut_ne_nullable(_ p: inout MutableSpan<myint>) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_mut_ne_nullable(_ p: UnsafeMutablePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<myint>() }|}}
//   expected-remark@7{{macro content: |    cb_myint_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_const(_ p: UnsafeBufferPointer<myint>) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_const(_ p: UnsafePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_myint_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_const_nonnull(_ p: UnsafeBufferPointer<myint>) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_const_nonnull(_ p: UnsafePointer<myint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_myint_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_const_nullable(_ p: UnsafeBufferPointer<myint>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_const_nullable(_ p: UnsafePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_myint_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_const_ne(_ p: Span<myint>) {}
// expected-expansion@-1:51{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_const_ne(_ p: UnsafePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<myint>() }|}}
//   expected-remark@7{{macro content: |    cb_myint_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_const_ne_nonnull(_ p: Span<myint>) {}
// expected-expansion@-1:59{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_const_ne_nonnull(_ p: UnsafePointer<myint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_myint_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_myint_const_ne_nullable(_ p: Span<myint>) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myint_const_ne_nullable(_ p: UnsafePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<myint>() }|}}
//   expected-remark@7{{macro content: |    cb_myint_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myconstint_const(_ p: UnsafeBufferPointer<myconstint>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myconstint_const(_ p: UnsafePointer<myconstint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_myconstint_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myconstint_const_nonnull(_ p: UnsafeBufferPointer<myconstint>) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myconstint_const_nonnull(_ p: UnsafePointer<myconstint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_myconstint_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_myconstint_const_nullable(_ p: UnsafeBufferPointer<myconstint>) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myconstint_const_nullable(_ p: UnsafePointer<myconstint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_myconstint_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myconstint_const_ne(_ p: Span<myconstint>) {}
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myconstint_const_ne(_ p: UnsafePointer<myconstint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<myconstint>() }|}}
//   expected-remark@7{{macro content: |    cb_myconstint_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myconstint_const_ne_nonnull(_ p: Span<myconstint>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myconstint_const_ne_nonnull(_ p: UnsafePointer<myconstint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_myconstint_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_myconstint_const_ne_nullable(_ p: Span<myconstint>) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myconstint_const_ne_nullable(_ p: UnsafePointer<myconstint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<myconstint>() }|}}
//   expected-remark@7{{macro content: |    cb_myconstint_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myintptr_mut(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myintptr_mut(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_myintptr_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myintptr_mut_nonnull(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myintptr_mut_nonnull(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_myintptr_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_myintptr_mut_nullable(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myintptr_mut_nullable(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_myintptr_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myintptr_mut_ne(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myintptr_mut_ne(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_myintptr_mut_ne(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_myintptr_mut_ne_nonnull(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myintptr_mut_ne_nonnull(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_myintptr_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_myintptr_mut_ne_nullable(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_myintptr_mut_ne_nullable(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_myintptr_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_count_first(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_reversed(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_reversed(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutablePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_mut_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_with_const(_ p: UnsafeMutableBufferPointer<CInt>, _ q: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_with_const(_ p: UnsafeMutablePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe q != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: q, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_mut_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_plain_ptr(_ p: UnsafeMutableBufferPointer<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_plain_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_noescape_ptr(_ p: UnsafeMutableBufferPointer<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_noescape_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_count_first(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_reversed(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_reversed(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutablePointer<CInt>, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_mut_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_with_const(_ p: UnsafeMutableBufferPointer<CInt>, _ q: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_with_const(_ p: UnsafeMutablePointer<CInt>, _ q: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: q, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_mut_nonnull_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_plain_ptr(_ p: UnsafeMutableBufferPointer<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_plain_ptr(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_noescape_ptr(_ p: UnsafeMutableBufferPointer<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_noescape_ptr(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_count_first(_ p: UnsafeMutableBufferPointer<CInt>?) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableBufferPointer<CInt>?) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_reversed(_ a: UnsafeMutableBufferPointer<CInt>?, _ b: UnsafeMutableBufferPointer<CInt>?) {}
// expected-expansion@-1:126{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_reversed(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutablePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_mut_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_with_const(_ p: UnsafeMutableBufferPointer<CInt>?, _ q: UnsafeBufferPointer<CInt>?) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_with_const(_ p: UnsafeMutablePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe q != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe q.map { unsafe UnsafeBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_mut_nullable_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_plain_ptr(_ p: UnsafeMutableBufferPointer<CInt>?, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_plain_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_noescape_ptr(_ p: UnsafeMutableBufferPointer<CInt>?, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_noescape_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_count_first(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_count_first(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_ne_ptr_first(out, &_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_reversed(_ a: inout MutableSpan<CInt>, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_reversed(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutablePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { MutableSpan<CInt>() }|}}
//   expected-remark@9{{macro content: |    cbon_int_mut_ne_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_with_const(_ p: inout MutableSpan<CInt>, _ q: Span<CInt>) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_with_const(_ p: UnsafeMutablePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe q != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@9{{macro content: |    cbon_int_mut_ne_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_plain_ptr(_ p: inout MutableSpan<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_plain_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_ne_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_noescape_ptr(_ p: inout MutableSpan<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_noescape_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_ne_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_count_first(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nonnull_count_first(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_ne_nonnull_ptr_first(out, &_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_reversed(_ a: inout MutableSpan<CInt>, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_reversed(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutablePointer<CInt>, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableSpan(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    cbon_int_mut_ne_nonnull_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_with_const(_ p: inout MutableSpan<CInt>, _ q: Span<CInt>) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_with_const(_ p: UnsafeMutablePointer<CInt>, _ q: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: q, count: _count1)|}}
//   expected-remark@9{{macro content: |    cbon_int_mut_ne_nonnull_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_plain_ptr(_ p: inout MutableSpan<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_plain_ptr(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_ne_nonnull_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_noescape_ptr(_ p: inout MutableSpan<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_noescape_ptr(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_ne_nonnull_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_count_first(_ p: inout MutableSpan<CInt>?) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_count_first(_ n: CInt, _ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nullable_count_first(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableSpan<CInt>?) {}
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_ne_nullable_ptr_first(out, &_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_reversed(_ a: inout MutableSpan<CInt>?, _ b: inout MutableSpan<CInt>?) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_reversed(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutablePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1: MutableSpan<CInt>? = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { nil }|}}
//   expected-remark@9{{macro content: |    cbon_int_mut_ne_nullable_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_with_const(_ p: inout MutableSpan<CInt>?, _ q: Span<CInt>?) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_with_const(_ p: UnsafeMutablePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe q != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1: Span<CInt>? = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count1) } else { nil }|}}
//   expected-remark@9{{macro content: |    cbon_int_mut_ne_nullable_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_plain_ptr(_ p: inout MutableSpan<CInt>?, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_plain_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_ne_nullable_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_noescape_ptr(_ p: inout MutableSpan<CInt>?, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_noescape_ptr(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_ne_nullable_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_count_first(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_count_first(_ n: CInt, _ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_reversed(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_reversed(_ a: UnsafePointer<CInt>?, _ b: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_const_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_plain_ptr(_ p: UnsafeBufferPointer<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_plain_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_noescape_ptr(_ p: UnsafeBufferPointer<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_noescape_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_count_first(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_count_first(_ n: CInt, _ p: UnsafePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_reversed(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_reversed(_ a: UnsafePointer<CInt>, _ b: UnsafePointer<CInt>, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_const_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_plain_ptr(_ p: UnsafeBufferPointer<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_plain_ptr(_ p: UnsafePointer<CInt>, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_noescape_ptr(_ p: UnsafeBufferPointer<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_noescape_ptr(_ p: UnsafePointer<CInt>, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_count_first(_ p: UnsafeBufferPointer<CInt>?) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_count_first(_ n: CInt, _ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeBufferPointer<CInt>?) {}
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_reversed(_ a: UnsafeBufferPointer<CInt>?, _ b: UnsafeBufferPointer<CInt>?) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_reversed(_ a: UnsafePointer<CInt>?, _ b: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_const_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_plain_ptr(_ p: UnsafeBufferPointer<CInt>?, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_plain_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_noescape_ptr(_ p: UnsafeBufferPointer<CInt>?, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_noescape_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_count_first(_ p: Span<CInt>) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_count_first(_ n: CInt, _ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: Span<CInt>) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_ne_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_reversed(_ a: Span<CInt>, _ b: Span<CInt>) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_reversed(_ a: UnsafePointer<CInt>?, _ b: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@9{{macro content: |    cbon_int_const_ne_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_plain_ptr(_ p: Span<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_plain_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_ne_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_noescape_ptr(_ p: Span<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_noescape_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_ne_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_count_first(_ p: Span<CInt>) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_count_first(_ n: CInt, _ p: UnsafePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: Span<CInt>) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_ne_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_reversed(_ a: Span<CInt>, _ b: Span<CInt>) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_reversed(_ a: UnsafePointer<CInt>, _ b: UnsafePointer<CInt>, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    cbon_int_const_ne_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_plain_ptr(_ p: Span<CInt>, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_plain_ptr(_ p: UnsafePointer<CInt>, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_ne_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_noescape_ptr(_ p: Span<CInt>, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_noescape_ptr(_ p: UnsafePointer<CInt>, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_ne_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_count_first(_ p: Span<CInt>?) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_count_first(_ n: CInt, _ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nullable_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: Span<CInt>?) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_ne_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_reversed(_ a: Span<CInt>?, _ b: Span<CInt>?) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_reversed(_ a: UnsafePointer<CInt>?, _ b: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1: Span<CInt>? = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { nil }|}}
//   expected-remark@9{{macro content: |    cbon_int_const_ne_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_plain_ptr(_ p: Span<CInt>?, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_plain_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_ne_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_noescape_ptr(_ p: Span<CInt>?, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_noescape_ptr(_ p: UnsafePointer<CInt>?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_ne_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_mut(_ p: UnsafeMutableBufferPointer<myint>) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_mut(_ p: UnsafeMutablePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myint_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_mut_nonnull(_ p: UnsafeMutableBufferPointer<myint>) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_mut_nonnull(_ p: UnsafeMutablePointer<myint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myint_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_mut_nullable(_ p: UnsafeMutableBufferPointer<myint>?) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_mut_nullable(_ p: UnsafeMutablePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myint_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_mut_ne(_ p: inout MutableSpan<myint>) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_mut_ne(_ p: UnsafeMutablePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<myint>() }|}}
//   expected-remark@6{{macro content: |    cbon_myint_mut_ne(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_mut_ne_nonnull(_ p: inout MutableSpan<myint>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_mut_ne_nonnull(_ p: UnsafeMutablePointer<myint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_myint_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_mut_ne_nullable(_ p: inout MutableSpan<myint>?) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_mut_ne_nullable(_ p: UnsafeMutablePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<myint>? = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_myint_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_const(_ p: UnsafeBufferPointer<myint>) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_const(_ p: UnsafePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myint_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_const_nonnull(_ p: UnsafeBufferPointer<myint>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_const_nonnull(_ p: UnsafePointer<myint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myint_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_const_nullable(_ p: UnsafeBufferPointer<myint>?) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_const_nullable(_ p: UnsafePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myint_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_const_ne(_ p: Span<myint>) {}
// expected-expansion@-1:53{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_const_ne(_ p: UnsafePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<myint>() }|}}
//   expected-remark@6{{macro content: |    cbon_myint_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_const_ne_nonnull(_ p: Span<myint>) {}
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_const_ne_nonnull(_ p: UnsafePointer<myint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_myint_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myint_const_ne_nullable(_ p: Span<myint>?) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myint_const_ne_nullable(_ p: UnsafePointer<myint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<myint>? = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_myint_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myconstint_const(_ p: UnsafeBufferPointer<myconstint>) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myconstint_const(_ p: UnsafePointer<myconstint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myconstint_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myconstint_const_nonnull(_ p: UnsafeBufferPointer<myconstint>) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myconstint_const_nonnull(_ p: UnsafePointer<myconstint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myconstint_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myconstint_const_nullable(_ p: UnsafeBufferPointer<myconstint>?) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myconstint_const_nullable(_ p: UnsafePointer<myconstint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myconstint_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myconstint_const_ne(_ p: Span<myconstint>) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myconstint_const_ne(_ p: UnsafePointer<myconstint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<myconstint>() }|}}
//   expected-remark@6{{macro content: |    cbon_myconstint_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myconstint_const_ne_nonnull(_ p: Span<myconstint>) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myconstint_const_ne_nonnull(_ p: UnsafePointer<myconstint>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_myconstint_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myconstint_const_ne_nullable(_ p: Span<myconstint>?) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myconstint_const_ne_nullable(_ p: UnsafePointer<myconstint>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<myconstint>? = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_myconstint_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myintptr_mut(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myintptr_mut(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myintptr_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myintptr_mut_nonnull(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myintptr_mut_nonnull(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myintptr_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myintptr_mut_nullable(_ p: UnsafeMutableBufferPointer<CInt>?) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myintptr_mut_nullable(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_myintptr_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myintptr_mut_ne(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myintptr_mut_ne(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_myintptr_mut_ne(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myintptr_mut_ne_nonnull(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myintptr_mut_ne_nonnull(_ p: UnsafeMutablePointer<CInt>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_myintptr_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_myintptr_mut_ne_nullable(_ p: inout MutableSpan<CInt>?) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_myintptr_mut_ne_nullable(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_myintptr_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_count_first(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_reversed(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_reversed(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutableRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_mut_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_with_const(_ p: UnsafeMutableRawBufferPointer, _ q: UnsafeRawBufferPointer) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_with_const(_ p: UnsafeMutableRawPointer?, _ q: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe q != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: q, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_mut_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_plain_ptr(_ p: UnsafeMutableRawBufferPointer, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_plain_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_noescape_ptr(_ p: UnsafeMutableRawBufferPointer, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_noescape_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_count_first(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_reversed(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_reversed(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutableRawPointer, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sb_void_mut_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_with_const(_ p: UnsafeMutableRawBufferPointer, _ q: UnsafeRawBufferPointer) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_with_const(_ p: UnsafeMutableRawPointer, _ q: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: q, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sb_void_mut_nonnull_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_plain_ptr(_ p: UnsafeMutableRawBufferPointer, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_plain_ptr(_ p: UnsafeMutableRawPointer, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_noescape_ptr(_ p: UnsafeMutableRawBufferPointer, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_noescape_ptr(_ p: UnsafeMutableRawPointer, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_count_first(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_nullable_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_reversed(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_reversed(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutableRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_mut_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_with_const(_ p: UnsafeMutableRawBufferPointer, _ q: UnsafeRawBufferPointer) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_with_const(_ p: UnsafeMutableRawPointer?, _ q: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe q != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: q, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_mut_nullable_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_plain_ptr(_ p: UnsafeMutableRawBufferPointer, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_plain_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_noescape_ptr(_ p: UnsafeMutableRawBufferPointer, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_noescape_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_count_first(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_count_first(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableRawSpan) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_ne_ptr_first(out, &_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_reversed(_ a: inout MutableRawSpan, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_reversed(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutableRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { MutableRawSpan() }|}}
//   expected-remark@11{{macro content: |    sb_void_mut_ne_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_with_const(_ p: inout MutableRawSpan, _ q: RawSpan) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_with_const(_ p: UnsafeMutableRawPointer?, _ q: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe q != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe q != nil { unsafe RawSpan(_unsafeStart: q!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@11{{macro content: |    sb_void_mut_ne_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_plain_ptr(_ p: inout MutableRawSpan, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_plain_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_ne_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_noescape_ptr(_ p: inout MutableRawSpan, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_noescape_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_ne_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_count_first(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_mut_ne_nonnull_count_first(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableRawSpan) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_ne_nonnull_ptr_first(out, &_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_reversed(_ a: inout MutableRawSpan, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_reversed(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutableRawPointer, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableRawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    sb_void_mut_ne_nonnull_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_with_const(_ p: inout MutableRawSpan, _ q: RawSpan) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_with_const(_ p: UnsafeMutableRawPointer, _ q: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe RawSpan(_unsafeStart: q, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    sb_void_mut_ne_nonnull_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_plain_ptr(_ p: inout MutableRawSpan, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_plain_ptr(_ p: UnsafeMutableRawPointer, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_ne_nonnull_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_noescape_ptr(_ p: inout MutableRawSpan, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_noescape_ptr(_ p: UnsafeMutableRawPointer, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_ne_nonnull_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_count_first(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_nullable_count_first(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableRawSpan) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_ne_nullable_ptr_first(out, &_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_reversed(_ a: inout MutableRawSpan, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_reversed(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutableRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { MutableRawSpan() }|}}
//   expected-remark@11{{macro content: |    sb_void_mut_ne_nullable_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_with_const(_ p: inout MutableRawSpan, _ q: RawSpan) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_with_const(_ p: UnsafeMutableRawPointer?, _ q: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe q != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe q != nil { unsafe RawSpan(_unsafeStart: q!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@11{{macro content: |    sb_void_mut_ne_nullable_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_plain_ptr(_ p: inout MutableRawSpan, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_plain_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_ne_nullable_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_noescape_ptr(_ p: inout MutableRawSpan, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_noescape_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_ne_nullable_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_count_first(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_count_first(_ n: CInt, _ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_reversed(_ a: UnsafeRawBufferPointer, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_reversed(_ a: UnsafeRawPointer?, _ b: UnsafeRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_const_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_plain_ptr(_ p: UnsafeRawBufferPointer, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_plain_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_noescape_ptr(_ p: UnsafeRawBufferPointer, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_noescape_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_count_first(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_count_first(_ n: CInt, _ p: UnsafeRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_reversed(_ a: UnsafeRawBufferPointer, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_reversed(_ a: UnsafeRawPointer, _ b: UnsafeRawPointer, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sb_void_const_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_plain_ptr(_ p: UnsafeRawBufferPointer, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_plain_ptr(_ p: UnsafeRawPointer, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_noescape_ptr(_ p: UnsafeRawBufferPointer, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_noescape_ptr(_ p: UnsafeRawPointer, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_count_first(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_count_first(_ n: CInt, _ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_nullable_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_reversed(_ a: UnsafeRawBufferPointer, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_reversed(_ a: UnsafeRawPointer?, _ b: UnsafeRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_const_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_plain_ptr(_ p: UnsafeRawBufferPointer, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_plain_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_noescape_ptr(_ p: UnsafeRawBufferPointer, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_noescape_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_count_first(_ p: RawSpan) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_count_first(_ n: CInt, _ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: RawSpan) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_ne_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_reversed(_ a: RawSpan, _ b: RawSpan) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_reversed(_ a: UnsafeRawPointer?, _ b: UnsafeRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@11{{macro content: |    sb_void_const_ne_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_plain_ptr(_ p: RawSpan, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_plain_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_ne_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_noescape_ptr(_ p: RawSpan, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_noescape_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_ne_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_count_first(_ p: RawSpan) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_count_first(_ n: CInt, _ p: UnsafeRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_const_ne_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: RawSpan) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_ne_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_reversed(_ a: RawSpan, _ b: RawSpan) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_reversed(_ a: UnsafeRawPointer, _ b: UnsafeRawPointer, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe RawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    sb_void_const_ne_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_plain_ptr(_ p: RawSpan, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_plain_ptr(_ p: UnsafeRawPointer, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_ne_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_noescape_ptr(_ p: RawSpan, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_noescape_ptr(_ p: UnsafeRawPointer, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_ne_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_count_first(_ p: RawSpan) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_count_first(_ n: CInt, _ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_nullable_count_first(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: RawSpan) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_ne_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_reversed(_ a: RawSpan, _ b: RawSpan) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_reversed(_ a: UnsafeRawPointer?, _ b: UnsafeRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@11{{macro content: |    sb_void_const_ne_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_plain_ptr(_ p: RawSpan, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_plain_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_ne_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_noescape_ptr(_ p: RawSpan, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_noescape_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_ne_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_mut(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_mut(_ p: UnsafeMutablePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_mybyte_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_mut_nonnull(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_mut_nonnull(_ p: UnsafeMutablePointer<mybyte>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_mybyte_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_mut_nullable(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_mut_nullable(_ p: UnsafeMutablePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_mybyte_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_mut_ne(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:59{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_mut_ne(_ p: UnsafeMutablePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_mybyte_mut_ne(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_mut_ne_nonnull(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_mut_ne_nonnull(_ p: UnsafeMutablePointer<mybyte>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_mybyte_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_mut_ne_nullable(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_mut_ne_nullable(_ p: UnsafeMutablePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_mybyte_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_const(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_const(_ p: UnsafePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_mybyte_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_const_nonnull(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_const_nonnull(_ p: UnsafePointer<mybyte>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_mybyte_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_const_nullable(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_const_nullable(_ p: UnsafePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_mybyte_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_const_ne(_ p: RawSpan) {}
// expected-expansion@-1:48{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_const_ne(_ p: UnsafePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_mybyte_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_const_ne_nonnull(_ p: RawSpan) {}
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_const_ne_nonnull(_ p: UnsafePointer<mybyte>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_mybyte_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_mybyte_const_ne_nullable(_ p: RawSpan) {}
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_mybyte_const_ne_nullable(_ p: UnsafePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_mybyte_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_count_first(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_reversed(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_reversed(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutableRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_mut_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_with_const(_ p: UnsafeMutableRawBufferPointer, _ q: UnsafeRawBufferPointer) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_with_const(_ p: UnsafeMutableRawPointer?, _ q: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe q != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: q, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_mut_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_plain_ptr(_ p: UnsafeMutableRawBufferPointer, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_plain_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_noescape_ptr(_ p: UnsafeMutableRawBufferPointer, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_noescape_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_count_first(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_reversed(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_reversed(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutableRawPointer, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_mut_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_with_const(_ p: UnsafeMutableRawBufferPointer, _ q: UnsafeRawBufferPointer) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_with_const(_ p: UnsafeMutableRawPointer, _ q: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: q, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_mut_nonnull_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_plain_ptr(_ p: UnsafeMutableRawBufferPointer, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_plain_ptr(_ p: UnsafeMutableRawPointer, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_noescape_ptr(_ p: UnsafeMutableRawBufferPointer, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_noescape_ptr(_ p: UnsafeMutableRawPointer, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_count_first(_ p: UnsafeMutableRawBufferPointer?) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nullable_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeMutableRawBufferPointer?) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_reversed(_ a: UnsafeMutableRawBufferPointer?, _ b: UnsafeMutableRawBufferPointer?) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_reversed(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutableRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_mut_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_with_const(_ p: UnsafeMutableRawBufferPointer?, _ q: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_with_const(_ p: UnsafeMutableRawPointer?, _ q: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe q != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe q.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_mut_nullable_with_const(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_plain_ptr(_ p: UnsafeMutableRawBufferPointer?, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_plain_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_noescape_ptr(_ p: UnsafeMutableRawBufferPointer?, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_noescape_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_count_first(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_count_first(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableRawSpan) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_ne_ptr_first(out, &_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_reversed(_ a: inout MutableRawSpan, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_reversed(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutableRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { MutableRawSpan() }|}}
//   expected-remark@9{{macro content: |    sbon_void_mut_ne_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_with_const(_ p: inout MutableRawSpan, _ q: RawSpan) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_with_const(_ p: UnsafeMutableRawPointer?, _ q: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe q != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = if unsafe q != nil { unsafe RawSpan(_unsafeStart: q!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@9{{macro content: |    sbon_void_mut_ne_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_plain_ptr(_ p: inout MutableRawSpan, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_plain_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_ne_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_noescape_ptr(_ p: inout MutableRawSpan, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_noescape_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_ne_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_count_first(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nonnull_count_first(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableRawSpan) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_ne_nonnull_ptr_first(out, &_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_reversed(_ a: inout MutableRawSpan, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_reversed(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutableRawPointer, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableRawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    sbon_void_mut_ne_nonnull_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_with_const(_ p: inout MutableRawSpan, _ q: RawSpan) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_with_const(_ p: UnsafeMutableRawPointer, _ q: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe RawSpan(_unsafeStart: q, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    sbon_void_mut_ne_nonnull_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_plain_ptr(_ p: inout MutableRawSpan, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_plain_ptr(_ p: UnsafeMutableRawPointer, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_ne_nonnull_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_noescape_ptr(_ p: inout MutableRawSpan, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_noescape_ptr(_ p: UnsafeMutableRawPointer, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_ne_nonnull_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_count_first(_ p: inout MutableRawSpan?) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_count_first(_ n: CInt, _ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nullable_count_first(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: inout MutableRawSpan?) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_ne_nullable_ptr_first(out, &_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_reversed(_ a: inout MutableRawSpan?, _ b: inout MutableRawSpan?) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_reversed(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutableRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1: MutableRawSpan? = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { nil }|}}
//   expected-remark@9{{macro content: |    sbon_void_mut_ne_nullable_reversed(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_with_const(_ p: inout MutableRawSpan?, _ q: RawSpan?) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_with_const(_ p: UnsafeMutableRawPointer?, _ q: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe q != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1: RawSpan? = if unsafe q != nil { unsafe RawSpan(_unsafeStart: q!, byteCount: _count1) } else { nil }|}}
//   expected-remark@9{{macro content: |    sbon_void_mut_ne_nullable_with_const(&_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_plain_ptr(_ p: inout MutableRawSpan?, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_plain_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_ne_nullable_plain_ptr(&_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_noescape_ptr(_ p: inout MutableRawSpan?, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_noescape_ptr(_ p: UnsafeMutableRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_ne_nullable_noescape_ptr(&_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_count_first(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_count_first(_ n: CInt, _ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_reversed(_ a: UnsafeRawBufferPointer, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_reversed(_ a: UnsafeRawPointer?, _ b: UnsafeRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_const_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_plain_ptr(_ p: UnsafeRawBufferPointer, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_plain_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_noescape_ptr(_ p: UnsafeRawBufferPointer, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_noescape_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_count_first(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_count_first(_ n: CInt, _ p: UnsafeRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_reversed(_ a: UnsafeRawBufferPointer, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_reversed(_ a: UnsafeRawPointer, _ b: UnsafeRawPointer, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_const_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_plain_ptr(_ p: UnsafeRawBufferPointer, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_plain_ptr(_ p: UnsafeRawPointer, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_noescape_ptr(_ p: UnsafeRawBufferPointer, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_noescape_ptr(_ p: UnsafeRawPointer, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_count_first(_ p: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_count_first(_ n: CInt, _ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nullable_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_reversed(_ a: UnsafeRawBufferPointer?, _ b: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_reversed(_ a: UnsafeRawPointer?, _ b: UnsafeRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_const_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_plain_ptr(_ p: UnsafeRawBufferPointer?, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_plain_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_noescape_ptr(_ p: UnsafeRawBufferPointer?, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_noescape_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_count_first(_ p: RawSpan) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_count_first(_ n: CInt, _ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: RawSpan) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_ne_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_reversed(_ a: RawSpan, _ b: RawSpan) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_reversed(_ a: UnsafeRawPointer?, _ b: UnsafeRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@9{{macro content: |    sbon_void_const_ne_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_plain_ptr(_ p: RawSpan, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_plain_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_ne_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_noescape_ptr(_ p: RawSpan, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_noescape_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_ne_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_count_first(_ p: RawSpan) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_count_first(_ n: CInt, _ p: UnsafeRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nonnull_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: RawSpan) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_ne_nonnull_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_reversed(_ a: RawSpan, _ b: RawSpan) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_reversed(_ a: UnsafeRawPointer, _ b: UnsafeRawPointer, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(m)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(n)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe RawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    sbon_void_const_ne_nonnull_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_plain_ptr(_ p: RawSpan, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_plain_ptr(_ p: UnsafeRawPointer, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_ne_nonnull_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_noescape_ptr(_ p: RawSpan, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_noescape_ptr(_ p: UnsafeRawPointer, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_ne_nonnull_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_count_first(_ p: RawSpan?) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_count_first(_ n: CInt, _ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nullable_count_first(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>!, _ p: RawSpan?) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_ptr_first(_ out: UnsafeMutablePointer<CInt>?, _ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_ne_nullable_ptr_first(out, _safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_reversed(_ a: RawSpan?, _ b: RawSpan?) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_reversed(_ a: UnsafeRawPointer?, _ b: UnsafeRawPointer?, _ n: CInt, _ m: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(m) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(n) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1: RawSpan? = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { nil }|}}
//   expected-remark@9{{macro content: |    sbon_void_const_ne_nullable_reversed(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_plain_ptr(_ p: RawSpan?, _ out: UnsafeMutablePointer<CInt>!) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_plain_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ out: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_ne_nullable_plain_ptr(_safeArg0, out)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_noescape_ptr(_ p: RawSpan?, _ q: UnsafePointer<CInt>!) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_noescape_ptr(_ p: UnsafeRawPointer?, _ n: CInt, _ q: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_ne_nullable_noescape_ptr(_safeArg0, q)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_mut(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_mut(_ p: UnsafeMutablePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_mybyte_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_mut_nonnull(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_mut_nonnull(_ p: UnsafeMutablePointer<mybyte>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_mybyte_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_mut_nullable(_ p: UnsafeMutableRawBufferPointer?) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_mut_nullable(_ p: UnsafeMutablePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_mybyte_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_mut_ne(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_mut_ne(_ p: UnsafeMutablePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_mybyte_mut_ne(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_mut_ne_nonnull(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_mut_ne_nonnull(_ p: UnsafeMutablePointer<mybyte>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_mybyte_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_mut_ne_nullable(_ p: inout MutableRawSpan?) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_mut_ne_nullable(_ p: UnsafeMutablePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_mybyte_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_const(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_const(_ p: UnsafePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_mybyte_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_const_nonnull(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_const_nonnull(_ p: UnsafePointer<mybyte>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_mybyte_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_const_nullable(_ p: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_const_nullable(_ p: UnsafePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_mybyte_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_const_ne(_ p: RawSpan) {}
// expected-expansion@-1:50{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_const_ne(_ p: UnsafePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_mybyte_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_const_ne_nonnull(_ p: RawSpan) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_const_ne_nonnull(_ p: UnsafePointer<mybyte>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_mybyte_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_mybyte_const_ne_nullable(_ p: RawSpan?) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_mybyte_const_ne_nullable(_ p: UnsafePointer<mybyte>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_mybyte_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
// expected-note@+1 36{{expanded from macro '__counted_by_or_null'}}
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))
#define __sized_by(x) __attribute__((__sized_by__(x)))
// expected-note@+1 32{{expanded from macro '__sized_by_or_null'}}
#define __sized_by_or_null(x) __attribute__((__sized_by_or_null__(x)))
#define __noescape __attribute__((noescape))

typedef int myint;
typedef const int myconstint;
typedef int *myintptr;
typedef unsigned char mybyte;

void cb_int_mut_count_first(int n, int * __counted_by(n) p);

void cb_int_mut_ptr_first(int *out, int * __counted_by(n) p, int n);

void cb_int_mut_reversed(int * __counted_by(m) a, int * __counted_by(n) b, int n, int m);

void cb_int_mut_with_const(int * __counted_by(n) p, const int * __counted_by(n) q, int n);

void cb_int_mut_plain_ptr(int * __counted_by(n) p, int n, int *out);

void cb_int_mut_noescape_ptr(int * __counted_by(n) p, int n, const int * __noescape q);

void cb_int_mut_nonnull_count_first(int n, int * _Nonnull __counted_by(n) p);

void cb_int_mut_nonnull_ptr_first(int *out, int * _Nonnull __counted_by(n) p, int n);

void cb_int_mut_nonnull_reversed(int * _Nonnull __counted_by(m) a, int * _Nonnull __counted_by(n) b, int n, int m);

void cb_int_mut_nonnull_with_const(int * _Nonnull __counted_by(n) p, const int * _Nonnull __counted_by(n) q, int n);

void cb_int_mut_nonnull_plain_ptr(int * _Nonnull __counted_by(n) p, int n, int *out);

void cb_int_mut_nonnull_noescape_ptr(int * _Nonnull __counted_by(n) p, int n, const int * __noescape q);

void cb_int_mut_nullable_count_first(int n, int * _Nullable __counted_by(n) p);

void cb_int_mut_nullable_ptr_first(int *out, int * _Nullable __counted_by(n) p, int n);

void cb_int_mut_nullable_reversed(int * _Nullable __counted_by(m) a, int * _Nullable __counted_by(n) b, int n, int m);

void cb_int_mut_nullable_with_const(int * _Nullable __counted_by(n) p, const int * _Nullable __counted_by(n) q, int n);

void cb_int_mut_nullable_plain_ptr(int * _Nullable __counted_by(n) p, int n, int *out);

void cb_int_mut_nullable_noescape_ptr(int * _Nullable __counted_by(n) p, int n, const int * __noescape q);

void cb_int_mut_ne_count_first(int n, int * __counted_by(n) __noescape p);

void cb_int_mut_ne_ptr_first(int *out, int * __counted_by(n) __noescape p, int n);

void cb_int_mut_ne_reversed(int * __counted_by(m) __noescape a, int * __counted_by(n) __noescape b, int n, int m);

void cb_int_mut_ne_with_const(int * __counted_by(n) __noescape p, const int * __counted_by(n) __noescape q, int n);

void cb_int_mut_ne_plain_ptr(int * __counted_by(n) __noescape p, int n, int *out);

void cb_int_mut_ne_noescape_ptr(int * __counted_by(n) __noescape p, int n, const int * __noescape q);

void cb_int_mut_ne_nonnull_count_first(int n, int * _Nonnull __counted_by(n) __noescape p);

void cb_int_mut_ne_nonnull_ptr_first(int *out, int * _Nonnull __counted_by(n) __noescape p, int n);

void cb_int_mut_ne_nonnull_reversed(int * _Nonnull __counted_by(m) __noescape a, int * _Nonnull __counted_by(n) __noescape b, int n, int m);

void cb_int_mut_ne_nonnull_with_const(int * _Nonnull __counted_by(n) __noescape p, const int * _Nonnull __counted_by(n) __noescape q, int n);

void cb_int_mut_ne_nonnull_plain_ptr(int * _Nonnull __counted_by(n) __noescape p, int n, int *out);

void cb_int_mut_ne_nonnull_noescape_ptr(int * _Nonnull __counted_by(n) __noescape p, int n, const int * __noescape q);

void cb_int_mut_ne_nullable_count_first(int n, int * _Nullable __counted_by(n) __noescape p);

void cb_int_mut_ne_nullable_ptr_first(int *out, int * _Nullable __counted_by(n) __noescape p, int n);

void cb_int_mut_ne_nullable_reversed(int * _Nullable __counted_by(m) __noescape a, int * _Nullable __counted_by(n) __noescape b, int n, int m);

void cb_int_mut_ne_nullable_with_const(int * _Nullable __counted_by(n) __noescape p, const int * _Nullable __counted_by(n) __noescape q, int n);

void cb_int_mut_ne_nullable_plain_ptr(int * _Nullable __counted_by(n) __noescape p, int n, int *out);

void cb_int_mut_ne_nullable_noescape_ptr(int * _Nullable __counted_by(n) __noescape p, int n, const int * __noescape q);

void cb_int_const_count_first(int n, const int * __counted_by(n) p);

void cb_int_const_ptr_first(int *out, const int * __counted_by(n) p, int n);

void cb_int_const_reversed(const int * __counted_by(m) a, const int * __counted_by(n) b, int n, int m);

void cb_int_const_plain_ptr(const int * __counted_by(n) p, int n, int *out);

void cb_int_const_noescape_ptr(const int * __counted_by(n) p, int n, const int * __noescape q);

void cb_int_const_nonnull_count_first(int n, const int * _Nonnull __counted_by(n) p);

void cb_int_const_nonnull_ptr_first(int *out, const int * _Nonnull __counted_by(n) p, int n);

void cb_int_const_nonnull_reversed(const int * _Nonnull __counted_by(m) a, const int * _Nonnull __counted_by(n) b, int n, int m);

void cb_int_const_nonnull_plain_ptr(const int * _Nonnull __counted_by(n) p, int n, int *out);

void cb_int_const_nonnull_noescape_ptr(const int * _Nonnull __counted_by(n) p, int n, const int * __noescape q);

void cb_int_const_nullable_count_first(int n, const int * _Nullable __counted_by(n) p);

void cb_int_const_nullable_ptr_first(int *out, const int * _Nullable __counted_by(n) p, int n);

void cb_int_const_nullable_reversed(const int * _Nullable __counted_by(m) a, const int * _Nullable __counted_by(n) b, int n, int m);

void cb_int_const_nullable_plain_ptr(const int * _Nullable __counted_by(n) p, int n, int *out);

void cb_int_const_nullable_noescape_ptr(const int * _Nullable __counted_by(n) p, int n, const int * __noescape q);

void cb_int_const_ne_count_first(int n, const int * __counted_by(n) __noescape p);

void cb_int_const_ne_ptr_first(int *out, const int * __counted_by(n) __noescape p, int n);

void cb_int_const_ne_reversed(const int * __counted_by(m) __noescape a, const int * __counted_by(n) __noescape b, int n, int m);

void cb_int_const_ne_plain_ptr(const int * __counted_by(n) __noescape p, int n, int *out);

void cb_int_const_ne_noescape_ptr(const int * __counted_by(n) __noescape p, int n, const int * __noescape q);

void cb_int_const_ne_nonnull_count_first(int n, const int * _Nonnull __counted_by(n) __noescape p);

void cb_int_const_ne_nonnull_ptr_first(int *out, const int * _Nonnull __counted_by(n) __noescape p, int n);

void cb_int_const_ne_nonnull_reversed(const int * _Nonnull __counted_by(m) __noescape a, const int * _Nonnull __counted_by(n) __noescape b, int n, int m);

void cb_int_const_ne_nonnull_plain_ptr(const int * _Nonnull __counted_by(n) __noescape p, int n, int *out);

void cb_int_const_ne_nonnull_noescape_ptr(const int * _Nonnull __counted_by(n) __noescape p, int n, const int * __noescape q);

void cb_int_const_ne_nullable_count_first(int n, const int * _Nullable __counted_by(n) __noescape p);

void cb_int_const_ne_nullable_ptr_first(int *out, const int * _Nullable __counted_by(n) __noescape p, int n);

void cb_int_const_ne_nullable_reversed(const int * _Nullable __counted_by(m) __noescape a, const int * _Nullable __counted_by(n) __noescape b, int n, int m);

void cb_int_const_ne_nullable_plain_ptr(const int * _Nullable __counted_by(n) __noescape p, int n, int *out);

void cb_int_const_ne_nullable_noescape_ptr(const int * _Nullable __counted_by(n) __noescape p, int n, const int * __noescape q);

void cb_myint_mut(myint * __counted_by(n) p, int n);

void cb_myint_mut_nonnull(myint * _Nonnull __counted_by(n) p, int n);

void cb_myint_mut_nullable(myint * _Nullable __counted_by(n) p, int n);

void cb_myint_mut_ne(myint * __counted_by(n) __noescape p, int n);

void cb_myint_mut_ne_nonnull(myint * _Nonnull __counted_by(n) __noescape p, int n);

void cb_myint_mut_ne_nullable(myint * _Nullable __counted_by(n) __noescape p, int n);

void cb_myint_const(const myint * __counted_by(n) p, int n);

void cb_myint_const_nonnull(const myint * _Nonnull __counted_by(n) p, int n);

void cb_myint_const_nullable(const myint * _Nullable __counted_by(n) p, int n);

void cb_myint_const_ne(const myint * __counted_by(n) __noescape p, int n);

void cb_myint_const_ne_nonnull(const myint * _Nonnull __counted_by(n) __noescape p, int n);

void cb_myint_const_ne_nullable(const myint * _Nullable __counted_by(n) __noescape p, int n);

void cb_myconstint_const(myconstint * __counted_by(n) p, int n);

void cb_myconstint_const_nonnull(myconstint * _Nonnull __counted_by(n) p, int n);

void cb_myconstint_const_nullable(myconstint * _Nullable __counted_by(n) p, int n);

void cb_myconstint_const_ne(myconstint * __counted_by(n) __noescape p, int n);

void cb_myconstint_const_ne_nonnull(myconstint * _Nonnull __counted_by(n) __noescape p, int n);

void cb_myconstint_const_ne_nullable(myconstint * _Nullable __counted_by(n) __noescape p, int n);

void cb_myintptr_mut(myintptr __counted_by(n) p, int n);

void cb_myintptr_mut_nonnull(myintptr _Nonnull __counted_by(n) p, int n);

void cb_myintptr_mut_nullable(myintptr _Nullable __counted_by(n) p, int n);

void cb_myintptr_mut_ne(myintptr __counted_by(n) __noescape p, int n);

void cb_myintptr_mut_ne_nonnull(myintptr _Nonnull __counted_by(n) __noescape p, int n);

void cb_myintptr_mut_ne_nullable(myintptr _Nullable __counted_by(n) __noescape p, int n);

void cbon_int_mut_count_first(int n, int * __counted_by_or_null(n) p);

void cbon_int_mut_ptr_first(int *out, int * __counted_by_or_null(n) p, int n);

void cbon_int_mut_reversed(int * __counted_by_or_null(m) a, int * __counted_by_or_null(n) b, int n, int m);

void cbon_int_mut_with_const(int * __counted_by_or_null(n) p, const int * __counted_by_or_null(n) q, int n);

void cbon_int_mut_plain_ptr(int * __counted_by_or_null(n) p, int n, int *out);

void cbon_int_mut_noescape_ptr(int * __counted_by_or_null(n) p, int n, const int * __noescape q);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_count_first(int n, int * _Nonnull __counted_by_or_null(n) p);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_ptr_first(int *out, int * _Nonnull __counted_by_or_null(n) p, int n);

// expected-warning@+1 2{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_reversed(int * _Nonnull __counted_by_or_null(m) a, int * _Nonnull __counted_by_or_null(n) b, int n, int m);

// expected-warning@+1 2{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_with_const(int * _Nonnull __counted_by_or_null(n) p, const int * _Nonnull __counted_by_or_null(n) q, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_plain_ptr(int * _Nonnull __counted_by_or_null(n) p, int n, int *out);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_noescape_ptr(int * _Nonnull __counted_by_or_null(n) p, int n, const int * __noescape q);

void cbon_int_mut_nullable_count_first(int n, int * _Nullable __counted_by_or_null(n) p);

void cbon_int_mut_nullable_ptr_first(int *out, int * _Nullable __counted_by_or_null(n) p, int n);

void cbon_int_mut_nullable_reversed(int * _Nullable __counted_by_or_null(m) a, int * _Nullable __counted_by_or_null(n) b, int n, int m);

void cbon_int_mut_nullable_with_const(int * _Nullable __counted_by_or_null(n) p, const int * _Nullable __counted_by_or_null(n) q, int n);

void cbon_int_mut_nullable_plain_ptr(int * _Nullable __counted_by_or_null(n) p, int n, int *out);

void cbon_int_mut_nullable_noescape_ptr(int * _Nullable __counted_by_or_null(n) p, int n, const int * __noescape q);

void cbon_int_mut_ne_count_first(int n, int * __counted_by_or_null(n) __noescape p);

void cbon_int_mut_ne_ptr_first(int *out, int * __counted_by_or_null(n) __noescape p, int n);

void cbon_int_mut_ne_reversed(int * __counted_by_or_null(m) __noescape a, int * __counted_by_or_null(n) __noescape b, int n, int m);

void cbon_int_mut_ne_with_const(int * __counted_by_or_null(n) __noescape p, const int * __counted_by_or_null(n) __noescape q, int n);

void cbon_int_mut_ne_plain_ptr(int * __counted_by_or_null(n) __noescape p, int n, int *out);

void cbon_int_mut_ne_noescape_ptr(int * __counted_by_or_null(n) __noescape p, int n, const int * __noescape q);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_count_first(int n, int * _Nonnull __counted_by_or_null(n) __noescape p);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_ptr_first(int *out, int * _Nonnull __counted_by_or_null(n) __noescape p, int n);

// expected-warning@+1 2{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_reversed(int * _Nonnull __counted_by_or_null(m) __noescape a, int * _Nonnull __counted_by_or_null(n) __noescape b, int n, int m);

// expected-warning@+1 2{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_with_const(int * _Nonnull __counted_by_or_null(n) __noescape p, const int * _Nonnull __counted_by_or_null(n) __noescape q, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_plain_ptr(int * _Nonnull __counted_by_or_null(n) __noescape p, int n, int *out);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_noescape_ptr(int * _Nonnull __counted_by_or_null(n) __noescape p, int n, const int * __noescape q);

void cbon_int_mut_ne_nullable_count_first(int n, int * _Nullable __counted_by_or_null(n) __noescape p);

void cbon_int_mut_ne_nullable_ptr_first(int *out, int * _Nullable __counted_by_or_null(n) __noescape p, int n);

void cbon_int_mut_ne_nullable_reversed(int * _Nullable __counted_by_or_null(m) __noescape a, int * _Nullable __counted_by_or_null(n) __noescape b, int n, int m);

void cbon_int_mut_ne_nullable_with_const(int * _Nullable __counted_by_or_null(n) __noescape p, const int * _Nullable __counted_by_or_null(n) __noescape q, int n);

void cbon_int_mut_ne_nullable_plain_ptr(int * _Nullable __counted_by_or_null(n) __noescape p, int n, int *out);

void cbon_int_mut_ne_nullable_noescape_ptr(int * _Nullable __counted_by_or_null(n) __noescape p, int n, const int * __noescape q);

void cbon_int_const_count_first(int n, const int * __counted_by_or_null(n) p);

void cbon_int_const_ptr_first(int *out, const int * __counted_by_or_null(n) p, int n);

void cbon_int_const_reversed(const int * __counted_by_or_null(m) a, const int * __counted_by_or_null(n) b, int n, int m);

void cbon_int_const_plain_ptr(const int * __counted_by_or_null(n) p, int n, int *out);

void cbon_int_const_noescape_ptr(const int * __counted_by_or_null(n) p, int n, const int * __noescape q);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_count_first(int n, const int * _Nonnull __counted_by_or_null(n) p);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_ptr_first(int *out, const int * _Nonnull __counted_by_or_null(n) p, int n);

// expected-warning@+1 2{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_reversed(const int * _Nonnull __counted_by_or_null(m) a, const int * _Nonnull __counted_by_or_null(n) b, int n, int m);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_plain_ptr(const int * _Nonnull __counted_by_or_null(n) p, int n, int *out);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_noescape_ptr(const int * _Nonnull __counted_by_or_null(n) p, int n, const int * __noescape q);

void cbon_int_const_nullable_count_first(int n, const int * _Nullable __counted_by_or_null(n) p);

void cbon_int_const_nullable_ptr_first(int *out, const int * _Nullable __counted_by_or_null(n) p, int n);

void cbon_int_const_nullable_reversed(const int * _Nullable __counted_by_or_null(m) a, const int * _Nullable __counted_by_or_null(n) b, int n, int m);

void cbon_int_const_nullable_plain_ptr(const int * _Nullable __counted_by_or_null(n) p, int n, int *out);

void cbon_int_const_nullable_noescape_ptr(const int * _Nullable __counted_by_or_null(n) p, int n, const int * __noescape q);

void cbon_int_const_ne_count_first(int n, const int * __counted_by_or_null(n) __noescape p);

void cbon_int_const_ne_ptr_first(int *out, const int * __counted_by_or_null(n) __noescape p, int n);

void cbon_int_const_ne_reversed(const int * __counted_by_or_null(m) __noescape a, const int * __counted_by_or_null(n) __noescape b, int n, int m);

void cbon_int_const_ne_plain_ptr(const int * __counted_by_or_null(n) __noescape p, int n, int *out);

void cbon_int_const_ne_noescape_ptr(const int * __counted_by_or_null(n) __noescape p, int n, const int * __noescape q);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_count_first(int n, const int * _Nonnull __counted_by_or_null(n) __noescape p);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_ptr_first(int *out, const int * _Nonnull __counted_by_or_null(n) __noescape p, int n);

// expected-warning@+1 2{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_reversed(const int * _Nonnull __counted_by_or_null(m) __noescape a, const int * _Nonnull __counted_by_or_null(n) __noescape b, int n, int m);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_plain_ptr(const int * _Nonnull __counted_by_or_null(n) __noescape p, int n, int *out);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_noescape_ptr(const int * _Nonnull __counted_by_or_null(n) __noescape p, int n, const int * __noescape q);

void cbon_int_const_ne_nullable_count_first(int n, const int * _Nullable __counted_by_or_null(n) __noescape p);

void cbon_int_const_ne_nullable_ptr_first(int *out, const int * _Nullable __counted_by_or_null(n) __noescape p, int n);

void cbon_int_const_ne_nullable_reversed(const int * _Nullable __counted_by_or_null(m) __noescape a, const int * _Nullable __counted_by_or_null(n) __noescape b, int n, int m);

void cbon_int_const_ne_nullable_plain_ptr(const int * _Nullable __counted_by_or_null(n) __noescape p, int n, int *out);

void cbon_int_const_ne_nullable_noescape_ptr(const int * _Nullable __counted_by_or_null(n) __noescape p, int n, const int * __noescape q);

void cbon_myint_mut(myint * __counted_by_or_null(n) p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_myint_mut_nonnull(myint * _Nonnull __counted_by_or_null(n) p, int n);

void cbon_myint_mut_nullable(myint * _Nullable __counted_by_or_null(n) p, int n);

void cbon_myint_mut_ne(myint * __counted_by_or_null(n) __noescape p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_myint_mut_ne_nonnull(myint * _Nonnull __counted_by_or_null(n) __noescape p, int n);

void cbon_myint_mut_ne_nullable(myint * _Nullable __counted_by_or_null(n) __noescape p, int n);

void cbon_myint_const(const myint * __counted_by_or_null(n) p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_myint_const_nonnull(const myint * _Nonnull __counted_by_or_null(n) p, int n);

void cbon_myint_const_nullable(const myint * _Nullable __counted_by_or_null(n) p, int n);

void cbon_myint_const_ne(const myint * __counted_by_or_null(n) __noescape p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_myint_const_ne_nonnull(const myint * _Nonnull __counted_by_or_null(n) __noescape p, int n);

void cbon_myint_const_ne_nullable(const myint * _Nullable __counted_by_or_null(n) __noescape p, int n);

void cbon_myconstint_const(myconstint * __counted_by_or_null(n) p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_myconstint_const_nonnull(myconstint * _Nonnull __counted_by_or_null(n) p, int n);

void cbon_myconstint_const_nullable(myconstint * _Nullable __counted_by_or_null(n) p, int n);

void cbon_myconstint_const_ne(myconstint * __counted_by_or_null(n) __noescape p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_myconstint_const_ne_nonnull(myconstint * _Nonnull __counted_by_or_null(n) __noescape p, int n);

void cbon_myconstint_const_ne_nullable(myconstint * _Nullable __counted_by_or_null(n) __noescape p, int n);

void cbon_myintptr_mut(myintptr __counted_by_or_null(n) p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_myintptr_mut_nonnull(myintptr _Nonnull __counted_by_or_null(n) p, int n);

void cbon_myintptr_mut_nullable(myintptr _Nullable __counted_by_or_null(n) p, int n);

void cbon_myintptr_mut_ne(myintptr __counted_by_or_null(n) __noescape p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_myintptr_mut_ne_nonnull(myintptr _Nonnull __counted_by_or_null(n) __noescape p, int n);

void cbon_myintptr_mut_ne_nullable(myintptr _Nullable __counted_by_or_null(n) __noescape p, int n);

void sb_void_mut_count_first(int n, void * __sized_by(n) p);

void sb_void_mut_ptr_first(int *out, void * __sized_by(n) p, int n);

void sb_void_mut_reversed(void * __sized_by(m) a, void * __sized_by(n) b, int n, int m);

void sb_void_mut_with_const(void * __sized_by(n) p, const void * __sized_by(n) q, int n);

void sb_void_mut_plain_ptr(void * __sized_by(n) p, int n, int *out);

void sb_void_mut_noescape_ptr(void * __sized_by(n) p, int n, const int * __noescape q);

void sb_void_mut_nonnull_count_first(int n, void * _Nonnull __sized_by(n) p);

void sb_void_mut_nonnull_ptr_first(int *out, void * _Nonnull __sized_by(n) p, int n);

void sb_void_mut_nonnull_reversed(void * _Nonnull __sized_by(m) a, void * _Nonnull __sized_by(n) b, int n, int m);

void sb_void_mut_nonnull_with_const(void * _Nonnull __sized_by(n) p, const void * _Nonnull __sized_by(n) q, int n);

void sb_void_mut_nonnull_plain_ptr(void * _Nonnull __sized_by(n) p, int n, int *out);

void sb_void_mut_nonnull_noescape_ptr(void * _Nonnull __sized_by(n) p, int n, const int * __noescape q);

void sb_void_mut_nullable_count_first(int n, void * _Nullable __sized_by(n) p);

void sb_void_mut_nullable_ptr_first(int *out, void * _Nullable __sized_by(n) p, int n);

void sb_void_mut_nullable_reversed(void * _Nullable __sized_by(m) a, void * _Nullable __sized_by(n) b, int n, int m);

void sb_void_mut_nullable_with_const(void * _Nullable __sized_by(n) p, const void * _Nullable __sized_by(n) q, int n);

void sb_void_mut_nullable_plain_ptr(void * _Nullable __sized_by(n) p, int n, int *out);

void sb_void_mut_nullable_noescape_ptr(void * _Nullable __sized_by(n) p, int n, const int * __noescape q);

void sb_void_mut_ne_count_first(int n, void * __sized_by(n) __noescape p);

void sb_void_mut_ne_ptr_first(int *out, void * __sized_by(n) __noescape p, int n);

void sb_void_mut_ne_reversed(void * __sized_by(m) __noescape a, void * __sized_by(n) __noescape b, int n, int m);

void sb_void_mut_ne_with_const(void * __sized_by(n) __noescape p, const void * __sized_by(n) __noescape q, int n);

void sb_void_mut_ne_plain_ptr(void * __sized_by(n) __noescape p, int n, int *out);

void sb_void_mut_ne_noescape_ptr(void * __sized_by(n) __noescape p, int n, const int * __noescape q);

void sb_void_mut_ne_nonnull_count_first(int n, void * _Nonnull __sized_by(n) __noescape p);

void sb_void_mut_ne_nonnull_ptr_first(int *out, void * _Nonnull __sized_by(n) __noescape p, int n);

void sb_void_mut_ne_nonnull_reversed(void * _Nonnull __sized_by(m) __noescape a, void * _Nonnull __sized_by(n) __noescape b, int n, int m);

void sb_void_mut_ne_nonnull_with_const(void * _Nonnull __sized_by(n) __noescape p, const void * _Nonnull __sized_by(n) __noescape q, int n);

void sb_void_mut_ne_nonnull_plain_ptr(void * _Nonnull __sized_by(n) __noescape p, int n, int *out);

void sb_void_mut_ne_nonnull_noescape_ptr(void * _Nonnull __sized_by(n) __noescape p, int n, const int * __noescape q);

void sb_void_mut_ne_nullable_count_first(int n, void * _Nullable __sized_by(n) __noescape p);

void sb_void_mut_ne_nullable_ptr_first(int *out, void * _Nullable __sized_by(n) __noescape p, int n);

void sb_void_mut_ne_nullable_reversed(void * _Nullable __sized_by(m) __noescape a, void * _Nullable __sized_by(n) __noescape b, int n, int m);

void sb_void_mut_ne_nullable_with_const(void * _Nullable __sized_by(n) __noescape p, const void * _Nullable __sized_by(n) __noescape q, int n);

void sb_void_mut_ne_nullable_plain_ptr(void * _Nullable __sized_by(n) __noescape p, int n, int *out);

void sb_void_mut_ne_nullable_noescape_ptr(void * _Nullable __sized_by(n) __noescape p, int n, const int * __noescape q);

void sb_void_const_count_first(int n, const void * __sized_by(n) p);

void sb_void_const_ptr_first(int *out, const void * __sized_by(n) p, int n);

void sb_void_const_reversed(const void * __sized_by(m) a, const void * __sized_by(n) b, int n, int m);

void sb_void_const_plain_ptr(const void * __sized_by(n) p, int n, int *out);

void sb_void_const_noescape_ptr(const void * __sized_by(n) p, int n, const int * __noescape q);

void sb_void_const_nonnull_count_first(int n, const void * _Nonnull __sized_by(n) p);

void sb_void_const_nonnull_ptr_first(int *out, const void * _Nonnull __sized_by(n) p, int n);

void sb_void_const_nonnull_reversed(const void * _Nonnull __sized_by(m) a, const void * _Nonnull __sized_by(n) b, int n, int m);

void sb_void_const_nonnull_plain_ptr(const void * _Nonnull __sized_by(n) p, int n, int *out);

void sb_void_const_nonnull_noescape_ptr(const void * _Nonnull __sized_by(n) p, int n, const int * __noescape q);

void sb_void_const_nullable_count_first(int n, const void * _Nullable __sized_by(n) p);

void sb_void_const_nullable_ptr_first(int *out, const void * _Nullable __sized_by(n) p, int n);

void sb_void_const_nullable_reversed(const void * _Nullable __sized_by(m) a, const void * _Nullable __sized_by(n) b, int n, int m);

void sb_void_const_nullable_plain_ptr(const void * _Nullable __sized_by(n) p, int n, int *out);

void sb_void_const_nullable_noescape_ptr(const void * _Nullable __sized_by(n) p, int n, const int * __noescape q);

void sb_void_const_ne_count_first(int n, const void * __sized_by(n) __noescape p);

void sb_void_const_ne_ptr_first(int *out, const void * __sized_by(n) __noescape p, int n);

void sb_void_const_ne_reversed(const void * __sized_by(m) __noescape a, const void * __sized_by(n) __noescape b, int n, int m);

void sb_void_const_ne_plain_ptr(const void * __sized_by(n) __noescape p, int n, int *out);

void sb_void_const_ne_noescape_ptr(const void * __sized_by(n) __noescape p, int n, const int * __noescape q);

void sb_void_const_ne_nonnull_count_first(int n, const void * _Nonnull __sized_by(n) __noescape p);

void sb_void_const_ne_nonnull_ptr_first(int *out, const void * _Nonnull __sized_by(n) __noescape p, int n);

void sb_void_const_ne_nonnull_reversed(const void * _Nonnull __sized_by(m) __noescape a, const void * _Nonnull __sized_by(n) __noescape b, int n, int m);

void sb_void_const_ne_nonnull_plain_ptr(const void * _Nonnull __sized_by(n) __noescape p, int n, int *out);

void sb_void_const_ne_nonnull_noescape_ptr(const void * _Nonnull __sized_by(n) __noescape p, int n, const int * __noescape q);

void sb_void_const_ne_nullable_count_first(int n, const void * _Nullable __sized_by(n) __noescape p);

void sb_void_const_ne_nullable_ptr_first(int *out, const void * _Nullable __sized_by(n) __noescape p, int n);

void sb_void_const_ne_nullable_reversed(const void * _Nullable __sized_by(m) __noescape a, const void * _Nullable __sized_by(n) __noescape b, int n, int m);

void sb_void_const_ne_nullable_plain_ptr(const void * _Nullable __sized_by(n) __noescape p, int n, int *out);

void sb_void_const_ne_nullable_noescape_ptr(const void * _Nullable __sized_by(n) __noescape p, int n, const int * __noescape q);

void sb_mybyte_mut(mybyte * __sized_by(n) p, int n);

void sb_mybyte_mut_nonnull(mybyte * _Nonnull __sized_by(n) p, int n);

void sb_mybyte_mut_nullable(mybyte * _Nullable __sized_by(n) p, int n);

void sb_mybyte_mut_ne(mybyte * __sized_by(n) __noescape p, int n);

void sb_mybyte_mut_ne_nonnull(mybyte * _Nonnull __sized_by(n) __noescape p, int n);

void sb_mybyte_mut_ne_nullable(mybyte * _Nullable __sized_by(n) __noescape p, int n);

void sb_mybyte_const(const mybyte * __sized_by(n) p, int n);

void sb_mybyte_const_nonnull(const mybyte * _Nonnull __sized_by(n) p, int n);

void sb_mybyte_const_nullable(const mybyte * _Nullable __sized_by(n) p, int n);

void sb_mybyte_const_ne(const mybyte * __sized_by(n) __noescape p, int n);

void sb_mybyte_const_ne_nonnull(const mybyte * _Nonnull __sized_by(n) __noescape p, int n);

void sb_mybyte_const_ne_nullable(const mybyte * _Nullable __sized_by(n) __noescape p, int n);

void sbon_void_mut_count_first(int n, void * __sized_by_or_null(n) p);

void sbon_void_mut_ptr_first(int *out, void * __sized_by_or_null(n) p, int n);

void sbon_void_mut_reversed(void * __sized_by_or_null(m) a, void * __sized_by_or_null(n) b, int n, int m);

void sbon_void_mut_with_const(void * __sized_by_or_null(n) p, const void * __sized_by_or_null(n) q, int n);

void sbon_void_mut_plain_ptr(void * __sized_by_or_null(n) p, int n, int *out);

void sbon_void_mut_noescape_ptr(void * __sized_by_or_null(n) p, int n, const int * __noescape q);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_count_first(int n, void * _Nonnull __sized_by_or_null(n) p);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_ptr_first(int *out, void * _Nonnull __sized_by_or_null(n) p, int n);

// expected-warning@+1 2{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_reversed(void * _Nonnull __sized_by_or_null(m) a, void * _Nonnull __sized_by_or_null(n) b, int n, int m);

// expected-warning@+1 2{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_with_const(void * _Nonnull __sized_by_or_null(n) p, const void * _Nonnull __sized_by_or_null(n) q, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_plain_ptr(void * _Nonnull __sized_by_or_null(n) p, int n, int *out);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_noescape_ptr(void * _Nonnull __sized_by_or_null(n) p, int n, const int * __noescape q);

void sbon_void_mut_nullable_count_first(int n, void * _Nullable __sized_by_or_null(n) p);

void sbon_void_mut_nullable_ptr_first(int *out, void * _Nullable __sized_by_or_null(n) p, int n);

void sbon_void_mut_nullable_reversed(void * _Nullable __sized_by_or_null(m) a, void * _Nullable __sized_by_or_null(n) b, int n, int m);

void sbon_void_mut_nullable_with_const(void * _Nullable __sized_by_or_null(n) p, const void * _Nullable __sized_by_or_null(n) q, int n);

void sbon_void_mut_nullable_plain_ptr(void * _Nullable __sized_by_or_null(n) p, int n, int *out);

void sbon_void_mut_nullable_noescape_ptr(void * _Nullable __sized_by_or_null(n) p, int n, const int * __noescape q);

void sbon_void_mut_ne_count_first(int n, void * __sized_by_or_null(n) __noescape p);

void sbon_void_mut_ne_ptr_first(int *out, void * __sized_by_or_null(n) __noescape p, int n);

void sbon_void_mut_ne_reversed(void * __sized_by_or_null(m) __noescape a, void * __sized_by_or_null(n) __noescape b, int n, int m);

void sbon_void_mut_ne_with_const(void * __sized_by_or_null(n) __noescape p, const void * __sized_by_or_null(n) __noescape q, int n);

void sbon_void_mut_ne_plain_ptr(void * __sized_by_or_null(n) __noescape p, int n, int *out);

void sbon_void_mut_ne_noescape_ptr(void * __sized_by_or_null(n) __noescape p, int n, const int * __noescape q);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_count_first(int n, void * _Nonnull __sized_by_or_null(n) __noescape p);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_ptr_first(int *out, void * _Nonnull __sized_by_or_null(n) __noescape p, int n);

// expected-warning@+1 2{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_reversed(void * _Nonnull __sized_by_or_null(m) __noescape a, void * _Nonnull __sized_by_or_null(n) __noescape b, int n, int m);

// expected-warning@+1 2{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_with_const(void * _Nonnull __sized_by_or_null(n) __noescape p, const void * _Nonnull __sized_by_or_null(n) __noescape q, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_plain_ptr(void * _Nonnull __sized_by_or_null(n) __noescape p, int n, int *out);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_noescape_ptr(void * _Nonnull __sized_by_or_null(n) __noescape p, int n, const int * __noescape q);

void sbon_void_mut_ne_nullable_count_first(int n, void * _Nullable __sized_by_or_null(n) __noescape p);

void sbon_void_mut_ne_nullable_ptr_first(int *out, void * _Nullable __sized_by_or_null(n) __noescape p, int n);

void sbon_void_mut_ne_nullable_reversed(void * _Nullable __sized_by_or_null(m) __noescape a, void * _Nullable __sized_by_or_null(n) __noescape b, int n, int m);

void sbon_void_mut_ne_nullable_with_const(void * _Nullable __sized_by_or_null(n) __noescape p, const void * _Nullable __sized_by_or_null(n) __noescape q, int n);

void sbon_void_mut_ne_nullable_plain_ptr(void * _Nullable __sized_by_or_null(n) __noescape p, int n, int *out);

void sbon_void_mut_ne_nullable_noescape_ptr(void * _Nullable __sized_by_or_null(n) __noescape p, int n, const int * __noescape q);

void sbon_void_const_count_first(int n, const void * __sized_by_or_null(n) p);

void sbon_void_const_ptr_first(int *out, const void * __sized_by_or_null(n) p, int n);

void sbon_void_const_reversed(const void * __sized_by_or_null(m) a, const void * __sized_by_or_null(n) b, int n, int m);

void sbon_void_const_plain_ptr(const void * __sized_by_or_null(n) p, int n, int *out);

void sbon_void_const_noescape_ptr(const void * __sized_by_or_null(n) p, int n, const int * __noescape q);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_count_first(int n, const void * _Nonnull __sized_by_or_null(n) p);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_ptr_first(int *out, const void * _Nonnull __sized_by_or_null(n) p, int n);

// expected-warning@+1 2{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_reversed(const void * _Nonnull __sized_by_or_null(m) a, const void * _Nonnull __sized_by_or_null(n) b, int n, int m);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_plain_ptr(const void * _Nonnull __sized_by_or_null(n) p, int n, int *out);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_noescape_ptr(const void * _Nonnull __sized_by_or_null(n) p, int n, const int * __noescape q);

void sbon_void_const_nullable_count_first(int n, const void * _Nullable __sized_by_or_null(n) p);

void sbon_void_const_nullable_ptr_first(int *out, const void * _Nullable __sized_by_or_null(n) p, int n);

void sbon_void_const_nullable_reversed(const void * _Nullable __sized_by_or_null(m) a, const void * _Nullable __sized_by_or_null(n) b, int n, int m);

void sbon_void_const_nullable_plain_ptr(const void * _Nullable __sized_by_or_null(n) p, int n, int *out);

void sbon_void_const_nullable_noescape_ptr(const void * _Nullable __sized_by_or_null(n) p, int n, const int * __noescape q);

void sbon_void_const_ne_count_first(int n, const void * __sized_by_or_null(n) __noescape p);

void sbon_void_const_ne_ptr_first(int *out, const void * __sized_by_or_null(n) __noescape p, int n);

void sbon_void_const_ne_reversed(const void * __sized_by_or_null(m) __noescape a, const void * __sized_by_or_null(n) __noescape b, int n, int m);

void sbon_void_const_ne_plain_ptr(const void * __sized_by_or_null(n) __noescape p, int n, int *out);

void sbon_void_const_ne_noescape_ptr(const void * __sized_by_or_null(n) __noescape p, int n, const int * __noescape q);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_count_first(int n, const void * _Nonnull __sized_by_or_null(n) __noescape p);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_ptr_first(int *out, const void * _Nonnull __sized_by_or_null(n) __noescape p, int n);

// expected-warning@+1 2{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_reversed(const void * _Nonnull __sized_by_or_null(m) __noescape a, const void * _Nonnull __sized_by_or_null(n) __noescape b, int n, int m);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_plain_ptr(const void * _Nonnull __sized_by_or_null(n) __noescape p, int n, int *out);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_noescape_ptr(const void * _Nonnull __sized_by_or_null(n) __noescape p, int n, const int * __noescape q);

void sbon_void_const_ne_nullable_count_first(int n, const void * _Nullable __sized_by_or_null(n) __noescape p);

void sbon_void_const_ne_nullable_ptr_first(int *out, const void * _Nullable __sized_by_or_null(n) __noescape p, int n);

void sbon_void_const_ne_nullable_reversed(const void * _Nullable __sized_by_or_null(m) __noescape a, const void * _Nullable __sized_by_or_null(n) __noescape b, int n, int m);

void sbon_void_const_ne_nullable_plain_ptr(const void * _Nullable __sized_by_or_null(n) __noescape p, int n, int *out);

void sbon_void_const_ne_nullable_noescape_ptr(const void * _Nullable __sized_by_or_null(n) __noescape p, int n, const int * __noescape q);

void sbon_mybyte_mut(mybyte * __sized_by_or_null(n) p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_mybyte_mut_nonnull(mybyte * _Nonnull __sized_by_or_null(n) p, int n);

void sbon_mybyte_mut_nullable(mybyte * _Nullable __sized_by_or_null(n) p, int n);

void sbon_mybyte_mut_ne(mybyte * __sized_by_or_null(n) __noescape p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_mybyte_mut_ne_nonnull(mybyte * _Nonnull __sized_by_or_null(n) __noescape p, int n);

void sbon_mybyte_mut_ne_nullable(mybyte * _Nullable __sized_by_or_null(n) __noescape p, int n);

void sbon_mybyte_const(const mybyte * __sized_by_or_null(n) p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_mybyte_const_nonnull(const mybyte * _Nonnull __sized_by_or_null(n) p, int n);

void sbon_mybyte_const_nullable(const mybyte * _Nullable __sized_by_or_null(n) p, int n);

void sbon_mybyte_const_ne(const mybyte * __sized_by_or_null(n) __noescape p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_mybyte_const_ne_nonnull(const mybyte * _Nonnull __sized_by_or_null(n) __noescape p, int n);

void sbon_mybyte_const_ne_nullable(const mybyte * _Nullable __sized_by_or_null(n) __noescape p, int n);

//--- header_diagnostics.swift
// Intentionally empty: see the RUN lines.
