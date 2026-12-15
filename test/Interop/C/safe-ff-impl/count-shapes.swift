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
// parameter whose count is a constant, a cast, a `size_t` parameter, or an
// `int` parameter that also bounds another pointer parameter.
//
// Each test function is named after its C declaration:
//
//   <attribute>_<pointee>_<mut|const>[_ne][_<nullability>]_<count>
//
// All parts describe the first pointer parameter.
//
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`,
//   `sb` for `__sized_by` or `sbon` for `__sized_by_or_null`.
// - <pointee>: `int` with `cb` and `cbon`, `void` with `sb` and `sbon`.
// - `mut` or `const`: the pointee is mutable or `const`.
// - `ne`: the parameter is `__noescape`.
// - <nullability>: `nonnull` for `_Nonnull` or `nullable` for `_Nullable`.
//   Omitted if the nullability is unspecified.
// - <count>:
//   - `literal`: the constant `4`;
//   - `cast`: `(size_t)n`, where `n` is an `int` parameter;
//   - `sizet`: a `size_t` parameter `n`;
//   - `shared_<attribute>`: an `int` parameter `len` that also bounds
//     another pointer parameter `b`, with that attribute and the same
//     `const`, `__noescape` and nullability. With `cb` or `cbon`, `b` is an
//     `int *`; with `sb` or `sbon`, it's a `void *`.

//--- test.swift
@c @implementation
public func cb_int_mut_literal(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_literal(_ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_literal(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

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
public func cb_int_mut_sizet(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_sizet(_ p: UnsafeMutablePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_shared_sb(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_shared_sb(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_shared_sbon(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_shared_sbon(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_mut_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_literal(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_literal(_ p: UnsafeMutablePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull_literal(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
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
public func cb_int_mut_nonnull_sizet(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_sizet(_ p: UnsafeMutablePointer<CInt>, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_shared_sb(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_shared_sb(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutableRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cb_int_mut_nonnull_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_shared_sbon(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_shared_sbon(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutableRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cb_int_mut_nonnull_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_literal(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_literal(_ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable_literal(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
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
public func cb_int_mut_nullable_sizet(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_sizet(_ p: UnsafeMutablePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_shared_sb(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_shared_sb(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_nullable_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_shared_sbon(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableRawBufferPointer?) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_shared_sbon(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_mut_nullable_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_literal(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_literal(_ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_literal(&_safeArg0)|}}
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
public func cb_int_mut_ne_sizet(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_sizet(_ p: UnsafeMutablePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_sizet(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_shared_sb(_ a: inout MutableSpan<CInt>, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_shared_sb(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { MutableRawSpan() }|}}
//   expected-remark@11{{macro content: |    cb_int_mut_ne_shared_sb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_shared_sbon(_ a: inout MutableSpan<CInt>, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_shared_sbon(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { MutableRawSpan() }|}}
//   expected-remark@10{{macro content: |    cb_int_mut_ne_shared_sbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_literal(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_literal(_ p: UnsafeMutablePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_mut_ne_nonnull_literal(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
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
public func cb_int_mut_ne_nonnull_sizet(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_sizet(_ p: UnsafeMutablePointer<CInt>, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_mut_ne_nonnull_sizet(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_shared_sb(_ a: inout MutableSpan<CInt>, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_shared_sb(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutableRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableRawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    cb_int_mut_ne_nonnull_shared_sb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_shared_sbon(_ a: inout MutableSpan<CInt>, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_shared_sbon(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutableRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableRawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    cb_int_mut_ne_nonnull_shared_sbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_literal(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_literal(_ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_nullable_literal(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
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
public func cb_int_mut_ne_nullable_sizet(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_sizet(_ p: UnsafeMutablePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_nullable_sizet(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_shared_sb(_ a: inout MutableSpan<CInt>, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_shared_sb(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { MutableRawSpan() }|}}
//   expected-remark@11{{macro content: |    cb_int_mut_ne_nullable_shared_sb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_shared_sbon(_ a: inout MutableSpan<CInt>, _ b: inout MutableRawSpan?) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_shared_sbon(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    var _safeArg1: MutableRawSpan? = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { nil }|}}
//   expected-remark@10{{macro content: |    cb_int_mut_ne_nullable_shared_sbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_literal(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_literal(_ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_literal(_safeArg0)|}}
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
public func cb_int_const_sizet(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_sizet(_ p: UnsafePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_shared_sb(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_shared_sb(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_shared_sbon(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_shared_sbon(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_const_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_literal(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_literal(_ p: UnsafePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull_literal(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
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
public func cb_int_const_nonnull_sizet(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_sizet(_ p: UnsafePointer<CInt>, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_shared_sb(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_shared_sb(_ a: UnsafePointer<CInt>, _ b: UnsafeRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cb_int_const_nonnull_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_shared_sbon(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_shared_sbon(_ a: UnsafePointer<CInt>, _ b: UnsafeRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cb_int_const_nonnull_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_literal(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_literal(_ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable_literal(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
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
public func cb_int_const_nullable_sizet(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_sizet(_ p: UnsafePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_shared_sb(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_shared_sb(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_nullable_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_shared_sbon(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_shared_sbon(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_const_nullable_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_literal(_ p: Span<CInt>) {}
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_literal(_ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_literal(_safeArg0)|}}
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
public func cb_int_const_ne_sizet(_ p: Span<CInt>) {}
// expected-expansion@-1:54{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_sizet(_ p: UnsafePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_shared_sb(_ a: Span<CInt>, _ b: RawSpan) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_shared_sb(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@11{{macro content: |    cb_int_const_ne_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_shared_sbon(_ a: Span<CInt>, _ b: RawSpan) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_shared_sbon(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@10{{macro content: |    cb_int_const_ne_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_literal(_ p: Span<CInt>) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_literal(_ p: UnsafePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_const_ne_nonnull_literal(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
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
public func cb_int_const_ne_nonnull_sizet(_ p: Span<CInt>) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_sizet(_ p: UnsafePointer<CInt>, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_const_ne_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_shared_sb(_ a: Span<CInt>, _ b: RawSpan) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_shared_sb(_ a: UnsafePointer<CInt>, _ b: UnsafeRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe RawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    cb_int_const_ne_nonnull_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_shared_sbon(_ a: Span<CInt>, _ b: RawSpan) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_shared_sbon(_ a: UnsafePointer<CInt>, _ b: UnsafeRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe RawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    cb_int_const_ne_nonnull_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_literal(_ p: Span<CInt>) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_literal(_ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_nullable_literal(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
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
public func cb_int_const_ne_nullable_sizet(_ p: Span<CInt>) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_sizet(_ p: UnsafePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_nullable_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_shared_sb(_ a: Span<CInt>, _ b: RawSpan) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_shared_sb(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@11{{macro content: |    cb_int_const_ne_nullable_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_shared_sbon(_ a: Span<CInt>, _ b: RawSpan?) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_shared_sbon(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1: RawSpan? = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { nil }|}}
//   expected-remark@10{{macro content: |    cb_int_const_ne_nullable_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_literal(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_literal(_ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_literal(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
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
public func cbon_int_mut_sizet(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_sizet(_ p: UnsafeMutablePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_shared_sb(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_shared_sb(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_shared_sbon(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_shared_sbon(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_mut_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_literal(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_literal(_ p: UnsafeMutablePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull_literal(_safeArg0)|}}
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
public func cbon_int_mut_nonnull_sizet(_ p: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_sizet(_ p: UnsafeMutablePointer<CInt>, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_shared_sb(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_shared_sb(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutableRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_mut_nonnull_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_shared_sbon(_ a: UnsafeMutableBufferPointer<CInt>, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_shared_sbon(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutableRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_mut_nonnull_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_literal(_ p: UnsafeMutableBufferPointer<CInt>?) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_literal(_ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable_literal(_safeArg0)|}}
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
public func cbon_int_mut_nullable_sizet(_ p: UnsafeMutableBufferPointer<CInt>?) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_sizet(_ p: UnsafeMutablePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_shared_sb(_ a: UnsafeMutableBufferPointer<CInt>?, _ b: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_shared_sb(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_nullable_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_shared_sbon(_ a: UnsafeMutableBufferPointer<CInt>?, _ b: UnsafeMutableRawBufferPointer?) {}
// expected-expansion@-1:126{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_shared_sbon(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_mut_nullable_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_literal(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_literal(_ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_literal(&_safeArg0)|}}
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
public func cbon_int_mut_ne_sizet(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_sizet(_ p: UnsafeMutablePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_sizet(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_shared_sb(_ a: inout MutableSpan<CInt>, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_shared_sb(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { MutableRawSpan() }|}}
//   expected-remark@10{{macro content: |    cbon_int_mut_ne_shared_sb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_shared_sbon(_ a: inout MutableSpan<CInt>, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_shared_sbon(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { MutableRawSpan() }|}}
//   expected-remark@9{{macro content: |    cbon_int_mut_ne_shared_sbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_literal(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_literal(_ p: UnsafeMutablePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nonnull_literal(&_safeArg0)|}}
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
public func cbon_int_mut_ne_nonnull_sizet(_ p: inout MutableSpan<CInt>) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_sizet(_ p: UnsafeMutablePointer<CInt>, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nonnull_sizet(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_shared_sb(_ a: inout MutableSpan<CInt>, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_shared_sb(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutableRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableRawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    cbon_int_mut_ne_nonnull_shared_sb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_shared_sbon(_ a: inout MutableSpan<CInt>, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_shared_sbon(_ a: UnsafeMutablePointer<CInt>, _ b: UnsafeMutableRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableRawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    cbon_int_mut_ne_nonnull_shared_sbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_literal(_ p: inout MutableSpan<CInt>?) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_literal(_ p: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nullable_literal(&_safeArg0)|}}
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
public func cbon_int_mut_ne_nullable_sizet(_ p: inout MutableSpan<CInt>?) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_sizet(_ p: UnsafeMutablePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe p != nil { unsafe MutableSpan(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nullable_sizet(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_shared_sb(_ a: inout MutableSpan<CInt>?, _ b: inout MutableRawSpan) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_shared_sb(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { MutableRawSpan() }|}}
//   expected-remark@10{{macro content: |    cbon_int_mut_ne_nullable_shared_sb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_shared_sbon(_ a: inout MutableSpan<CInt>?, _ b: inout MutableRawSpan?) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_shared_sbon(_ a: UnsafeMutablePointer<CInt>?, _ b: UnsafeMutableRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe a != nil { unsafe MutableSpan(_unsafeStart: a!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1: MutableRawSpan? = if unsafe b != nil { unsafe MutableRawSpan(_unsafeStart: b!, byteCount: _count1) } else { nil }|}}
//   expected-remark@9{{macro content: |    cbon_int_mut_ne_nullable_shared_sbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_literal(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_literal(_ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_literal(_safeArg0)|}}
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
public func cbon_int_const_sizet(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_sizet(_ p: UnsafePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_shared_sb(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_shared_sb(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_shared_sbon(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_shared_sbon(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_const_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_literal(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_literal(_ p: UnsafePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull_literal(_safeArg0)|}}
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
public func cbon_int_const_nonnull_sizet(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_sizet(_ p: UnsafePointer<CInt>, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_shared_sb(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_shared_sb(_ a: UnsafePointer<CInt>, _ b: UnsafeRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_const_nonnull_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_shared_sbon(_ a: UnsafeBufferPointer<CInt>, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_shared_sbon(_ a: UnsafePointer<CInt>, _ b: UnsafeRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_const_nonnull_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_literal(_ p: UnsafeBufferPointer<CInt>?) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_literal(_ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable_literal(_safeArg0)|}}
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
public func cbon_int_const_nullable_sizet(_ p: UnsafeBufferPointer<CInt>?) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_sizet(_ p: UnsafePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_shared_sb(_ a: UnsafeBufferPointer<CInt>?, _ b: UnsafeRawBufferPointer) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_shared_sb(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeRawBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_nullable_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_shared_sbon(_ a: UnsafeBufferPointer<CInt>?, _ b: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_shared_sbon(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@9{{macro content: |    unsafe cbon_int_const_nullable_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_literal(_ p: Span<CInt>) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_literal(_ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_literal(_safeArg0)|}}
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
public func cbon_int_const_ne_sizet(_ p: Span<CInt>) {}
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_sizet(_ p: UnsafePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_shared_sb(_ a: Span<CInt>, _ b: RawSpan) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_shared_sb(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@10{{macro content: |    cbon_int_const_ne_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_shared_sbon(_ a: Span<CInt>, _ b: RawSpan) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_shared_sbon(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@9{{macro content: |    cbon_int_const_ne_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_literal(_ p: Span<CInt>) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_literal(_ p: UnsafePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nonnull_literal(_safeArg0)|}}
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
public func cbon_int_const_ne_nonnull_sizet(_ p: Span<CInt>) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_sizet(_ p: UnsafePointer<CInt>, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_shared_sb(_ a: Span<CInt>, _ b: RawSpan) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_shared_sb(_ a: UnsafePointer<CInt>, _ b: UnsafeRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe RawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    cbon_int_const_ne_nonnull_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_shared_sbon(_ a: Span<CInt>, _ b: RawSpan) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_shared_sbon(_ a: UnsafePointer<CInt>, _ b: UnsafeRawPointer, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe RawSpan(_unsafeStart: b, byteCount: _count1)|}}
//   expected-remark@9{{macro content: |    cbon_int_const_ne_nonnull_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_literal(_ p: Span<CInt>?) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_literal(_ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nullable_literal(_safeArg0)|}}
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
public func cbon_int_const_ne_nullable_sizet(_ p: Span<CInt>?) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_sizet(_ p: UnsafePointer<CInt>?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe p != nil { unsafe Span(_unsafeStart: p!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nullable_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_shared_sb(_ a: Span<CInt>?, _ b: RawSpan) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_shared_sb(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { RawSpan() }|}}
//   expected-remark@10{{macro content: |    cbon_int_const_ne_nullable_shared_sb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_shared_sbon(_ a: Span<CInt>?, _ b: RawSpan?) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_shared_sbon(_ a: UnsafePointer<CInt>?, _ b: UnsafeRawPointer?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe a != nil { unsafe Span(_unsafeStart: a!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1: RawSpan? = if unsafe b != nil { unsafe RawSpan(_unsafeStart: b!, byteCount: _count1) } else { nil }|}}
//   expected-remark@9{{macro content: |    cbon_int_const_ne_nullable_shared_sbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_literal(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_literal(_ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_literal(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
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
public func sb_void_mut_sizet(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_sizet(_ p: UnsafeMutableRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_shared_cb(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_shared_cb(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_mut_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_shared_cbon(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_shared_cbon(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_void_mut_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_literal(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_literal(_ p: UnsafeMutableRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_nonnull_literal(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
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
public func sb_void_mut_nonnull_sizet(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_sizet(_ p: UnsafeMutableRawPointer, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_shared_cb(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_shared_cb(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sb_void_mut_nonnull_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_shared_cbon(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:122{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_shared_cbon(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sb_void_mut_nonnull_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_literal(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_literal(_ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_nullable_literal(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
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
public func sb_void_mut_nullable_sizet(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_sizet(_ p: UnsafeMutableRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_nullable_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_shared_cb(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_shared_cb(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_mut_nullable_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_shared_cbon(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableBufferPointer<CInt>?) {}
// expected-expansion@-1:124{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_shared_cbon(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@10{{macro content: |    unsafe sb_void_mut_nullable_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_literal(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_literal(_ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_literal(&_safeArg0)|}}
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
public func sb_void_mut_ne_sizet(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_sizet(_ p: UnsafeMutableRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_sizet(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_shared_cb(_ a: inout MutableRawSpan, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_shared_cb(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { MutableSpan<CInt>() }|}}
//   expected-remark@11{{macro content: |    sb_void_mut_ne_shared_cb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_shared_cbon(_ a: inout MutableRawSpan, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_shared_cbon(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { MutableSpan<CInt>() }|}}
//   expected-remark@10{{macro content: |    sb_void_mut_ne_shared_cbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_literal(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_literal(_ p: UnsafeMutableRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_mut_ne_nonnull_literal(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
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
public func sb_void_mut_ne_nonnull_sizet(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_sizet(_ p: UnsafeMutableRawPointer, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_mut_ne_nonnull_sizet(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_shared_cb(_ a: inout MutableRawSpan, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_shared_cb(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableSpan(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    sb_void_mut_ne_nonnull_shared_cb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_shared_cbon(_ a: inout MutableRawSpan, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_shared_cbon(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableSpan(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    sb_void_mut_ne_nonnull_shared_cbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_literal(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_literal(_ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_nullable_literal(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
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
public func sb_void_mut_ne_nullable_sizet(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_sizet(_ p: UnsafeMutableRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_nullable_sizet(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_shared_cb(_ a: inout MutableRawSpan, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_shared_cb(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { MutableSpan<CInt>() }|}}
//   expected-remark@11{{macro content: |    sb_void_mut_ne_nullable_shared_cb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_shared_cbon(_ a: inout MutableRawSpan, _ b: inout MutableSpan<CInt>?) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_shared_cbon(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    var _safeArg1: MutableSpan<CInt>? = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { nil }|}}
//   expected-remark@10{{macro content: |    sb_void_mut_ne_nullable_shared_cbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_literal(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_literal(_ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_literal(_safeArg0)|}}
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
public func sb_void_const_sizet(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_sizet(_ p: UnsafeRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_shared_cb(_ a: UnsafeRawBufferPointer, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_shared_cb(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_const_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_shared_cbon(_ a: UnsafeRawBufferPointer, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_shared_cbon(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_void_const_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_literal(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_literal(_ p: UnsafeRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_nonnull_literal(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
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
public func sb_void_const_nonnull_sizet(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_sizet(_ p: UnsafeRawPointer, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_shared_cb(_ a: UnsafeRawBufferPointer, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_shared_cb(_ a: UnsafeRawPointer, _ b: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sb_void_const_nonnull_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_shared_cbon(_ a: UnsafeRawBufferPointer, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_shared_cbon(_ a: UnsafeRawPointer, _ b: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sb_void_const_nonnull_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_literal(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_literal(_ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_nullable_literal(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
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
public func sb_void_const_nullable_sizet(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_sizet(_ p: UnsafeRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_nullable_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_shared_cb(_ a: UnsafeRawBufferPointer, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_shared_cb(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_const_nullable_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_shared_cbon(_ a: UnsafeRawBufferPointer, _ b: UnsafeBufferPointer<CInt>?) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_shared_cbon(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@10{{macro content: |    unsafe sb_void_const_nullable_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_literal(_ p: RawSpan) {}
// expected-expansion@-1:54{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_literal(_ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_literal(_safeArg0)|}}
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
public func sb_void_const_ne_sizet(_ p: RawSpan) {}
// expected-expansion@-1:52{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_sizet(_ p: UnsafeRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_shared_cb(_ a: RawSpan, _ b: Span<CInt>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_shared_cb(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@11{{macro content: |    sb_void_const_ne_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_shared_cbon(_ a: RawSpan, _ b: Span<CInt>) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_shared_cbon(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@10{{macro content: |    sb_void_const_ne_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_literal(_ p: RawSpan) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_literal(_ p: UnsafeRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_const_ne_nonnull_literal(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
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
public func sb_void_const_ne_nonnull_sizet(_ p: RawSpan) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_sizet(_ p: UnsafeRawPointer, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_const_ne_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_shared_cb(_ a: RawSpan, _ b: Span<CInt>) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_shared_cb(_ a: UnsafeRawPointer, _ b: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    sb_void_const_ne_nonnull_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_shared_cbon(_ a: RawSpan, _ b: Span<CInt>) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_shared_cbon(_ a: UnsafeRawPointer, _ b: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    sb_void_const_ne_nonnull_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_literal(_ p: RawSpan) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_literal(_ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_nullable_literal(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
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
public func sb_void_const_ne_nullable_sizet(_ p: RawSpan) {}
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_sizet(_ p: UnsafeRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_nullable_sizet(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_shared_cb(_ a: RawSpan, _ b: Span<CInt>) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_shared_cb(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@11{{macro content: |    sb_void_const_ne_nullable_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_shared_cbon(_ a: RawSpan, _ b: Span<CInt>?) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_shared_cbon(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe a != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1: Span<CInt>? = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { nil }|}}
//   expected-remark@10{{macro content: |    sb_void_const_ne_nullable_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_literal(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_literal(_ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_literal(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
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
public func sbon_void_mut_sizet(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_sizet(_ p: UnsafeMutableRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_shared_cb(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_shared_cb(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_mut_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_shared_cbon(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_shared_cbon(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_mut_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_literal(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_literal(_ p: UnsafeMutableRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nonnull_literal(_safeArg0)|}}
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
public func sbon_void_mut_nonnull_sizet(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_sizet(_ p: UnsafeMutableRawPointer, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_shared_cb(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:122{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_shared_cb(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_mut_nonnull_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_shared_cbon(_ a: UnsafeMutableRawBufferPointer, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:124{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_shared_cbon(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_mut_nonnull_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_literal(_ p: UnsafeMutableRawBufferPointer?) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_literal(_ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nullable_literal(_safeArg0)|}}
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
public func sbon_void_mut_nullable_sizet(_ p: UnsafeMutableRawBufferPointer?) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_sizet(_ p: UnsafeMutableRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nullable_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_shared_cb(_ a: UnsafeMutableRawBufferPointer?, _ b: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:124{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_shared_cb(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_mut_nullable_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_shared_cbon(_ a: UnsafeMutableRawBufferPointer?, _ b: UnsafeMutableBufferPointer<CInt>?) {}
// expected-expansion@-1:127{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_shared_cbon(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_mut_nullable_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_literal(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_literal(_ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_literal(&_safeArg0)|}}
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
public func sbon_void_mut_ne_sizet(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_sizet(_ p: UnsafeMutableRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_sizet(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_shared_cb(_ a: inout MutableRawSpan, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_shared_cb(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { MutableSpan<CInt>() }|}}
//   expected-remark@10{{macro content: |    sbon_void_mut_ne_shared_cb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_shared_cbon(_ a: inout MutableRawSpan, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_shared_cbon(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { MutableSpan<CInt>() }|}}
//   expected-remark@9{{macro content: |    sbon_void_mut_ne_shared_cbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_literal(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_literal(_ p: UnsafeMutableRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nonnull_literal(&_safeArg0)|}}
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
public func sbon_void_mut_ne_nonnull_sizet(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_sizet(_ p: UnsafeMutableRawPointer, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nonnull_sizet(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_shared_cb(_ a: inout MutableRawSpan, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_shared_cb(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableSpan(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    sbon_void_mut_ne_nonnull_shared_cb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_shared_cbon(_ a: inout MutableRawSpan, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_shared_cbon(_ a: UnsafeMutableRawPointer, _ b: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1 = unsafe MutableSpan(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    sbon_void_mut_ne_nonnull_shared_cbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_literal(_ p: inout MutableRawSpan?) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_literal(_ p: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nullable_literal(&_safeArg0)|}}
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
public func sbon_void_mut_ne_nullable_sizet(_ p: inout MutableRawSpan?) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_sizet(_ p: UnsafeMutableRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nullable_sizet(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_shared_cb(_ a: inout MutableRawSpan?, _ b: inout MutableSpan<CInt>) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_shared_cb(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    var _safeArg1 = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { MutableSpan<CInt>() }|}}
//   expected-remark@10{{macro content: |    sbon_void_mut_ne_nullable_shared_cb(&_safeArg0, &_safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_shared_cbon(_ a: inout MutableRawSpan?, _ b: inout MutableSpan<CInt>?) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_shared_cbon(_ a: UnsafeMutableRawPointer?, _ b: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe a != nil { unsafe MutableRawSpan(_unsafeStart: a!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    var _safeArg1: MutableSpan<CInt>? = if unsafe b != nil { unsafe MutableSpan(_unsafeStart: b!, count: _count1) } else { nil }|}}
//   expected-remark@9{{macro content: |    sbon_void_mut_ne_nullable_shared_cbon(&_safeArg0, &_safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_literal(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_literal(_ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_literal(_safeArg0)|}}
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
public func sbon_void_const_sizet(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_sizet(_ p: UnsafeRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_shared_cb(_ a: UnsafeRawBufferPointer, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_shared_cb(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_const_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_shared_cbon(_ a: UnsafeRawBufferPointer, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_shared_cbon(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_const_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_literal(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_literal(_ p: UnsafeRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nonnull_literal(_safeArg0)|}}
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
public func sbon_void_const_nonnull_sizet(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_sizet(_ p: UnsafeRawPointer, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_shared_cb(_ a: UnsafeRawBufferPointer, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_shared_cb(_ a: UnsafeRawPointer, _ b: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_const_nonnull_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_shared_cbon(_ a: UnsafeRawBufferPointer, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_shared_cbon(_ a: UnsafeRawPointer, _ b: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: a, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_const_nonnull_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_literal(_ p: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_literal(_ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nullable_literal(_safeArg0)|}}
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
public func sbon_void_const_nullable_sizet(_ p: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_sizet(_ p: UnsafeRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nullable_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_shared_cb(_ a: UnsafeRawBufferPointer?, _ b: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_shared_cb(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeBufferPointer(start: b, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_const_nullable_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_shared_cbon(_ a: UnsafeRawBufferPointer?, _ b: UnsafeBufferPointer<CInt>?) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_shared_cbon(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe a.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe b.map { unsafe UnsafeBufferPointer(start: $0, count: _count1) }|}}
//   expected-remark@9{{macro content: |    unsafe sbon_void_const_nullable_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_literal(_ p: RawSpan) {}
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_literal(_ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_literal(_safeArg0)|}}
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
public func sbon_void_const_ne_sizet(_ p: RawSpan) {}
// expected-expansion@-1:54{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_sizet(_ p: UnsafeRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_shared_cb(_ a: RawSpan, _ b: Span<CInt>) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_shared_cb(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@10{{macro content: |    sbon_void_const_ne_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_shared_cbon(_ a: RawSpan, _ b: Span<CInt>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_shared_cbon(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@9{{macro content: |    sbon_void_const_ne_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_literal(_ p: RawSpan) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_literal(_ p: UnsafeRawPointer) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nonnull_literal(_safeArg0)|}}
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
public func sbon_void_const_ne_nonnull_sizet(_ p: RawSpan) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_sizet(_ p: UnsafeRawPointer, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nonnull_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_shared_cb(_ a: RawSpan, _ b: Span<CInt>) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_shared_cb(_ a: UnsafeRawPointer, _ b: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    sbon_void_const_ne_nonnull_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_shared_cbon(_ a: RawSpan, _ b: Span<CInt>) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_shared_cbon(_ a: UnsafeRawPointer, _ b: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: a, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1 = unsafe Span(_unsafeStart: b, count: _count1)|}}
//   expected-remark@9{{macro content: |    sbon_void_const_ne_nonnull_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_literal(_ p: RawSpan?) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_literal(_ p: UnsafeRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(CInt(4)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nullable_literal(_safeArg0)|}}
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

@c @implementation
public func sbon_void_const_ne_nullable_sizet(_ p: RawSpan?) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_sizet(_ p: UnsafeRawPointer?, _ n: Int) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nullable_sizet(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_shared_cb(_ a: RawSpan?, _ b: Span<CInt>) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_shared_cb(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe b != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { Span<CInt>() }|}}
//   expected-remark@10{{macro content: |    sbon_void_const_ne_nullable_shared_cb(_safeArg0, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_shared_cbon(_ a: RawSpan?, _ b: Span<CInt>?) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_shared_cbon(_ a: UnsafeRawPointer?, _ b: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe a != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe a != nil { unsafe RawSpan(_unsafeStart: a!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = (unsafe b != nil) ? Int(len) : 0|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@8{{macro content: |    let _safeArg1: Span<CInt>? = if unsafe b != nil { unsafe Span(_unsafeStart: b!, count: _count1) } else { nil }|}}
//   expected-remark@9{{macro content: |    sbon_void_const_ne_nullable_shared_cbon(_safeArg0, _safeArg1)|}}
//   expected-remark@10{{macro content: |}|}}
// }}

//--- test.h
#include <stddef.h>

// expected-note@+1 4{{expanded from macro '__counted_by'}}
#define __counted_by(x) __attribute__((__counted_by__(x)))
// expected-note@+1 28{{expanded from macro '__counted_by_or_null'}}
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))
// expected-note@+1 4{{expanded from macro '__sized_by'}}
#define __sized_by(x) __attribute__((__sized_by__(x)))
// expected-note@+1 28{{expanded from macro '__sized_by_or_null'}}
#define __sized_by_or_null(x) __attribute__((__sized_by_or_null__(x)))
#define __noescape __attribute__((noescape))

void cb_int_mut_literal(int * __counted_by(4) p);

void cb_int_mut_cast(int * __counted_by((size_t)n) p, int n);

void cb_int_mut_sizet(int * __counted_by(n) p, size_t n);

void cb_int_mut_shared_sb(int * __counted_by(len) a, void * __sized_by(len) b, int len);

void cb_int_mut_shared_sbon(int * __counted_by(len) a, void * __sized_by_or_null(len) b, int len);

void cb_int_mut_nonnull_literal(int * _Nonnull __counted_by(4) p);

void cb_int_mut_nonnull_cast(int * _Nonnull __counted_by((size_t)n) p, int n);

void cb_int_mut_nonnull_sizet(int * _Nonnull __counted_by(n) p, size_t n);

void cb_int_mut_nonnull_shared_sb(int * _Nonnull __counted_by(len) a, void * _Nonnull __sized_by(len) b, int len);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void cb_int_mut_nonnull_shared_sbon(int * _Nonnull __counted_by(len) a, void * _Nonnull __sized_by_or_null(len) b, int len);

// expected-warning@+1{{combining '__counted_by' with non-zero count (which cannot be null) and '_Nullable'; did you mean '__counted_by_or_null' instead?}}
void cb_int_mut_nullable_literal(int * _Nullable __counted_by(4) p);

void cb_int_mut_nullable_cast(int * _Nullable __counted_by((size_t)n) p, int n);

void cb_int_mut_nullable_sizet(int * _Nullable __counted_by(n) p, size_t n);

void cb_int_mut_nullable_shared_sb(int * _Nullable __counted_by(len) a, void * _Nullable __sized_by(len) b, int len);

void cb_int_mut_nullable_shared_sbon(int * _Nullable __counted_by(len) a, void * _Nullable __sized_by_or_null(len) b, int len);

void cb_int_mut_ne_literal(int * __counted_by(4) __noescape p);

void cb_int_mut_ne_cast(int * __counted_by((size_t)n) __noescape p, int n);

void cb_int_mut_ne_sizet(int * __counted_by(n) __noescape p, size_t n);

void cb_int_mut_ne_shared_sb(int * __counted_by(len) __noescape a, void * __sized_by(len) __noescape b, int len);

void cb_int_mut_ne_shared_sbon(int * __counted_by(len) __noescape a, void * __sized_by_or_null(len) __noescape b, int len);

void cb_int_mut_ne_nonnull_literal(int * _Nonnull __counted_by(4) __noescape p);

void cb_int_mut_ne_nonnull_cast(int * _Nonnull __counted_by((size_t)n) __noescape p, int n);

void cb_int_mut_ne_nonnull_sizet(int * _Nonnull __counted_by(n) __noescape p, size_t n);

void cb_int_mut_ne_nonnull_shared_sb(int * _Nonnull __counted_by(len) __noescape a, void * _Nonnull __sized_by(len) __noescape b, int len);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void cb_int_mut_ne_nonnull_shared_sbon(int * _Nonnull __counted_by(len) __noescape a, void * _Nonnull __sized_by_or_null(len) __noescape b, int len);

// expected-warning@+1{{combining '__counted_by' with non-zero count (which cannot be null) and '_Nullable'; did you mean '__counted_by_or_null' instead?}}
void cb_int_mut_ne_nullable_literal(int * _Nullable __counted_by(4) __noescape p);

void cb_int_mut_ne_nullable_cast(int * _Nullable __counted_by((size_t)n) __noescape p, int n);

void cb_int_mut_ne_nullable_sizet(int * _Nullable __counted_by(n) __noescape p, size_t n);

void cb_int_mut_ne_nullable_shared_sb(int * _Nullable __counted_by(len) __noescape a, void * _Nullable __sized_by(len) __noescape b, int len);

void cb_int_mut_ne_nullable_shared_sbon(int * _Nullable __counted_by(len) __noescape a, void * _Nullable __sized_by_or_null(len) __noescape b, int len);

void cb_int_const_literal(const int * __counted_by(4) p);

void cb_int_const_cast(const int * __counted_by((size_t)n) p, int n);

void cb_int_const_sizet(const int * __counted_by(n) p, size_t n);

void cb_int_const_shared_sb(const int * __counted_by(len) a, const void * __sized_by(len) b, int len);

void cb_int_const_shared_sbon(const int * __counted_by(len) a, const void * __sized_by_or_null(len) b, int len);

void cb_int_const_nonnull_literal(const int * _Nonnull __counted_by(4) p);

void cb_int_const_nonnull_cast(const int * _Nonnull __counted_by((size_t)n) p, int n);

void cb_int_const_nonnull_sizet(const int * _Nonnull __counted_by(n) p, size_t n);

void cb_int_const_nonnull_shared_sb(const int * _Nonnull __counted_by(len) a, const void * _Nonnull __sized_by(len) b, int len);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void cb_int_const_nonnull_shared_sbon(const int * _Nonnull __counted_by(len) a, const void * _Nonnull __sized_by_or_null(len) b, int len);

// expected-warning@+1{{combining '__counted_by' with non-zero count (which cannot be null) and '_Nullable'; did you mean '__counted_by_or_null' instead?}}
void cb_int_const_nullable_literal(const int * _Nullable __counted_by(4) p);

void cb_int_const_nullable_cast(const int * _Nullable __counted_by((size_t)n) p, int n);

void cb_int_const_nullable_sizet(const int * _Nullable __counted_by(n) p, size_t n);

void cb_int_const_nullable_shared_sb(const int * _Nullable __counted_by(len) a, const void * _Nullable __sized_by(len) b, int len);

void cb_int_const_nullable_shared_sbon(const int * _Nullable __counted_by(len) a, const void * _Nullable __sized_by_or_null(len) b, int len);

void cb_int_const_ne_literal(const int * __counted_by(4) __noescape p);

void cb_int_const_ne_cast(const int * __counted_by((size_t)n) __noescape p, int n);

void cb_int_const_ne_sizet(const int * __counted_by(n) __noescape p, size_t n);

void cb_int_const_ne_shared_sb(const int * __counted_by(len) __noescape a, const void * __sized_by(len) __noescape b, int len);

void cb_int_const_ne_shared_sbon(const int * __counted_by(len) __noescape a, const void * __sized_by_or_null(len) __noescape b, int len);

void cb_int_const_ne_nonnull_literal(const int * _Nonnull __counted_by(4) __noescape p);

void cb_int_const_ne_nonnull_cast(const int * _Nonnull __counted_by((size_t)n) __noescape p, int n);

void cb_int_const_ne_nonnull_sizet(const int * _Nonnull __counted_by(n) __noescape p, size_t n);

void cb_int_const_ne_nonnull_shared_sb(const int * _Nonnull __counted_by(len) __noescape a, const void * _Nonnull __sized_by(len) __noescape b, int len);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void cb_int_const_ne_nonnull_shared_sbon(const int * _Nonnull __counted_by(len) __noescape a, const void * _Nonnull __sized_by_or_null(len) __noescape b, int len);

// expected-warning@+1{{combining '__counted_by' with non-zero count (which cannot be null) and '_Nullable'; did you mean '__counted_by_or_null' instead?}}
void cb_int_const_ne_nullable_literal(const int * _Nullable __counted_by(4) __noescape p);

void cb_int_const_ne_nullable_cast(const int * _Nullable __counted_by((size_t)n) __noescape p, int n);

void cb_int_const_ne_nullable_sizet(const int * _Nullable __counted_by(n) __noescape p, size_t n);

void cb_int_const_ne_nullable_shared_sb(const int * _Nullable __counted_by(len) __noescape a, const void * _Nullable __sized_by(len) __noescape b, int len);

void cb_int_const_ne_nullable_shared_sbon(const int * _Nullable __counted_by(len) __noescape a, const void * _Nullable __sized_by_or_null(len) __noescape b, int len);

void cbon_int_mut_literal(int * __counted_by_or_null(4) p);

void cbon_int_mut_cast(int * __counted_by_or_null((size_t)n) p, int n);

void cbon_int_mut_sizet(int * __counted_by_or_null(n) p, size_t n);

void cbon_int_mut_shared_sb(int * __counted_by_or_null(len) a, void * __sized_by(len) b, int len);

void cbon_int_mut_shared_sbon(int * __counted_by_or_null(len) a, void * __sized_by_or_null(len) b, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_literal(int * _Nonnull __counted_by_or_null(4) p);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_cast(int * _Nonnull __counted_by_or_null((size_t)n) p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_sizet(int * _Nonnull __counted_by_or_null(n) p, size_t n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_shared_sb(int * _Nonnull __counted_by_or_null(len) a, void * _Nonnull __sized_by(len) b, int len);

// expected-warning@+2{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void cbon_int_mut_nonnull_shared_sbon(int * _Nonnull __counted_by_or_null(len) a, void * _Nonnull __sized_by_or_null(len) b, int len);

void cbon_int_mut_nullable_literal(int * _Nullable __counted_by_or_null(4) p);

void cbon_int_mut_nullable_cast(int * _Nullable __counted_by_or_null((size_t)n) p, int n);

void cbon_int_mut_nullable_sizet(int * _Nullable __counted_by_or_null(n) p, size_t n);

void cbon_int_mut_nullable_shared_sb(int * _Nullable __counted_by_or_null(len) a, void * _Nullable __sized_by(len) b, int len);

void cbon_int_mut_nullable_shared_sbon(int * _Nullable __counted_by_or_null(len) a, void * _Nullable __sized_by_or_null(len) b, int len);

void cbon_int_mut_ne_literal(int * __counted_by_or_null(4) __noescape p);

void cbon_int_mut_ne_cast(int * __counted_by_or_null((size_t)n) __noescape p, int n);

void cbon_int_mut_ne_sizet(int * __counted_by_or_null(n) __noescape p, size_t n);

void cbon_int_mut_ne_shared_sb(int * __counted_by_or_null(len) __noescape a, void * __sized_by(len) __noescape b, int len);

void cbon_int_mut_ne_shared_sbon(int * __counted_by_or_null(len) __noescape a, void * __sized_by_or_null(len) __noescape b, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_literal(int * _Nonnull __counted_by_or_null(4) __noescape p);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_cast(int * _Nonnull __counted_by_or_null((size_t)n) __noescape p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_sizet(int * _Nonnull __counted_by_or_null(n) __noescape p, size_t n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_shared_sb(int * _Nonnull __counted_by_or_null(len) __noescape a, void * _Nonnull __sized_by(len) __noescape b, int len);

// expected-warning@+2{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void cbon_int_mut_ne_nonnull_shared_sbon(int * _Nonnull __counted_by_or_null(len) __noescape a, void * _Nonnull __sized_by_or_null(len) __noescape b, int len);

void cbon_int_mut_ne_nullable_literal(int * _Nullable __counted_by_or_null(4) __noescape p);

void cbon_int_mut_ne_nullable_cast(int * _Nullable __counted_by_or_null((size_t)n) __noescape p, int n);

void cbon_int_mut_ne_nullable_sizet(int * _Nullable __counted_by_or_null(n) __noescape p, size_t n);

void cbon_int_mut_ne_nullable_shared_sb(int * _Nullable __counted_by_or_null(len) __noescape a, void * _Nullable __sized_by(len) __noescape b, int len);

void cbon_int_mut_ne_nullable_shared_sbon(int * _Nullable __counted_by_or_null(len) __noescape a, void * _Nullable __sized_by_or_null(len) __noescape b, int len);

void cbon_int_const_literal(const int * __counted_by_or_null(4) p);

void cbon_int_const_cast(const int * __counted_by_or_null((size_t)n) p, int n);

void cbon_int_const_sizet(const int * __counted_by_or_null(n) p, size_t n);

void cbon_int_const_shared_sb(const int * __counted_by_or_null(len) a, const void * __sized_by(len) b, int len);

void cbon_int_const_shared_sbon(const int * __counted_by_or_null(len) a, const void * __sized_by_or_null(len) b, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_literal(const int * _Nonnull __counted_by_or_null(4) p);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_cast(const int * _Nonnull __counted_by_or_null((size_t)n) p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_sizet(const int * _Nonnull __counted_by_or_null(n) p, size_t n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_shared_sb(const int * _Nonnull __counted_by_or_null(len) a, const void * _Nonnull __sized_by(len) b, int len);

// expected-warning@+2{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void cbon_int_const_nonnull_shared_sbon(const int * _Nonnull __counted_by_or_null(len) a, const void * _Nonnull __sized_by_or_null(len) b, int len);

void cbon_int_const_nullable_literal(const int * _Nullable __counted_by_or_null(4) p);

void cbon_int_const_nullable_cast(const int * _Nullable __counted_by_or_null((size_t)n) p, int n);

void cbon_int_const_nullable_sizet(const int * _Nullable __counted_by_or_null(n) p, size_t n);

void cbon_int_const_nullable_shared_sb(const int * _Nullable __counted_by_or_null(len) a, const void * _Nullable __sized_by(len) b, int len);

void cbon_int_const_nullable_shared_sbon(const int * _Nullable __counted_by_or_null(len) a, const void * _Nullable __sized_by_or_null(len) b, int len);

void cbon_int_const_ne_literal(const int * __counted_by_or_null(4) __noescape p);

void cbon_int_const_ne_cast(const int * __counted_by_or_null((size_t)n) __noescape p, int n);

void cbon_int_const_ne_sizet(const int * __counted_by_or_null(n) __noescape p, size_t n);

void cbon_int_const_ne_shared_sb(const int * __counted_by_or_null(len) __noescape a, const void * __sized_by(len) __noescape b, int len);

void cbon_int_const_ne_shared_sbon(const int * __counted_by_or_null(len) __noescape a, const void * __sized_by_or_null(len) __noescape b, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_literal(const int * _Nonnull __counted_by_or_null(4) __noescape p);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_cast(const int * _Nonnull __counted_by_or_null((size_t)n) __noescape p, int n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_sizet(const int * _Nonnull __counted_by_or_null(n) __noescape p, size_t n);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_shared_sb(const int * _Nonnull __counted_by_or_null(len) __noescape a, const void * _Nonnull __sized_by(len) __noescape b, int len);

// expected-warning@+2{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void cbon_int_const_ne_nonnull_shared_sbon(const int * _Nonnull __counted_by_or_null(len) __noescape a, const void * _Nonnull __sized_by_or_null(len) __noescape b, int len);

void cbon_int_const_ne_nullable_literal(const int * _Nullable __counted_by_or_null(4) __noescape p);

void cbon_int_const_ne_nullable_cast(const int * _Nullable __counted_by_or_null((size_t)n) __noescape p, int n);

void cbon_int_const_ne_nullable_sizet(const int * _Nullable __counted_by_or_null(n) __noescape p, size_t n);

void cbon_int_const_ne_nullable_shared_sb(const int * _Nullable __counted_by_or_null(len) __noescape a, const void * _Nullable __sized_by(len) __noescape b, int len);

void cbon_int_const_ne_nullable_shared_sbon(const int * _Nullable __counted_by_or_null(len) __noescape a, const void * _Nullable __sized_by_or_null(len) __noescape b, int len);

void sb_void_mut_literal(void * __sized_by(4) p);

void sb_void_mut_cast(void * __sized_by((size_t)n) p, int n);

void sb_void_mut_sizet(void * __sized_by(n) p, size_t n);

void sb_void_mut_shared_cb(void * __sized_by(len) a, int * __counted_by(len) b, int len);

void sb_void_mut_shared_cbon(void * __sized_by(len) a, int * __counted_by_or_null(len) b, int len);

void sb_void_mut_nonnull_literal(void * _Nonnull __sized_by(4) p);

void sb_void_mut_nonnull_cast(void * _Nonnull __sized_by((size_t)n) p, int n);

void sb_void_mut_nonnull_sizet(void * _Nonnull __sized_by(n) p, size_t n);

void sb_void_mut_nonnull_shared_cb(void * _Nonnull __sized_by(len) a, int * _Nonnull __counted_by(len) b, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void sb_void_mut_nonnull_shared_cbon(void * _Nonnull __sized_by(len) a, int * _Nonnull __counted_by_or_null(len) b, int len);

// expected-warning@+1{{combining '__sized_by' with non-zero size (which cannot be null) and '_Nullable'; did you mean '__sized_by_or_null' instead?}}
void sb_void_mut_nullable_literal(void * _Nullable __sized_by(4) p);

void sb_void_mut_nullable_cast(void * _Nullable __sized_by((size_t)n) p, int n);

void sb_void_mut_nullable_sizet(void * _Nullable __sized_by(n) p, size_t n);

void sb_void_mut_nullable_shared_cb(void * _Nullable __sized_by(len) a, int * _Nullable __counted_by(len) b, int len);

void sb_void_mut_nullable_shared_cbon(void * _Nullable __sized_by(len) a, int * _Nullable __counted_by_or_null(len) b, int len);

void sb_void_mut_ne_literal(void * __sized_by(4) __noescape p);

void sb_void_mut_ne_cast(void * __sized_by((size_t)n) __noescape p, int n);

void sb_void_mut_ne_sizet(void * __sized_by(n) __noescape p, size_t n);

void sb_void_mut_ne_shared_cb(void * __sized_by(len) __noescape a, int * __counted_by(len) __noescape b, int len);

void sb_void_mut_ne_shared_cbon(void * __sized_by(len) __noescape a, int * __counted_by_or_null(len) __noescape b, int len);

void sb_void_mut_ne_nonnull_literal(void * _Nonnull __sized_by(4) __noescape p);

void sb_void_mut_ne_nonnull_cast(void * _Nonnull __sized_by((size_t)n) __noescape p, int n);

void sb_void_mut_ne_nonnull_sizet(void * _Nonnull __sized_by(n) __noescape p, size_t n);

void sb_void_mut_ne_nonnull_shared_cb(void * _Nonnull __sized_by(len) __noescape a, int * _Nonnull __counted_by(len) __noescape b, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void sb_void_mut_ne_nonnull_shared_cbon(void * _Nonnull __sized_by(len) __noescape a, int * _Nonnull __counted_by_or_null(len) __noescape b, int len);

// expected-warning@+1{{combining '__sized_by' with non-zero size (which cannot be null) and '_Nullable'; did you mean '__sized_by_or_null' instead?}}
void sb_void_mut_ne_nullable_literal(void * _Nullable __sized_by(4) __noescape p);

void sb_void_mut_ne_nullable_cast(void * _Nullable __sized_by((size_t)n) __noescape p, int n);

void sb_void_mut_ne_nullable_sizet(void * _Nullable __sized_by(n) __noescape p, size_t n);

void sb_void_mut_ne_nullable_shared_cb(void * _Nullable __sized_by(len) __noescape a, int * _Nullable __counted_by(len) __noescape b, int len);

void sb_void_mut_ne_nullable_shared_cbon(void * _Nullable __sized_by(len) __noescape a, int * _Nullable __counted_by_or_null(len) __noescape b, int len);

void sb_void_const_literal(const void * __sized_by(4) p);

void sb_void_const_cast(const void * __sized_by((size_t)n) p, int n);

void sb_void_const_sizet(const void * __sized_by(n) p, size_t n);

void sb_void_const_shared_cb(const void * __sized_by(len) a, const int * __counted_by(len) b, int len);

void sb_void_const_shared_cbon(const void * __sized_by(len) a, const int * __counted_by_or_null(len) b, int len);

void sb_void_const_nonnull_literal(const void * _Nonnull __sized_by(4) p);

void sb_void_const_nonnull_cast(const void * _Nonnull __sized_by((size_t)n) p, int n);

void sb_void_const_nonnull_sizet(const void * _Nonnull __sized_by(n) p, size_t n);

void sb_void_const_nonnull_shared_cb(const void * _Nonnull __sized_by(len) a, const int * _Nonnull __counted_by(len) b, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void sb_void_const_nonnull_shared_cbon(const void * _Nonnull __sized_by(len) a, const int * _Nonnull __counted_by_or_null(len) b, int len);

// expected-warning@+1{{combining '__sized_by' with non-zero size (which cannot be null) and '_Nullable'; did you mean '__sized_by_or_null' instead?}}
void sb_void_const_nullable_literal(const void * _Nullable __sized_by(4) p);

void sb_void_const_nullable_cast(const void * _Nullable __sized_by((size_t)n) p, int n);

void sb_void_const_nullable_sizet(const void * _Nullable __sized_by(n) p, size_t n);

void sb_void_const_nullable_shared_cb(const void * _Nullable __sized_by(len) a, const int * _Nullable __counted_by(len) b, int len);

void sb_void_const_nullable_shared_cbon(const void * _Nullable __sized_by(len) a, const int * _Nullable __counted_by_or_null(len) b, int len);

void sb_void_const_ne_literal(const void * __sized_by(4) __noescape p);

void sb_void_const_ne_cast(const void * __sized_by((size_t)n) __noescape p, int n);

void sb_void_const_ne_sizet(const void * __sized_by(n) __noescape p, size_t n);

void sb_void_const_ne_shared_cb(const void * __sized_by(len) __noescape a, const int * __counted_by(len) __noescape b, int len);

void sb_void_const_ne_shared_cbon(const void * __sized_by(len) __noescape a, const int * __counted_by_or_null(len) __noescape b, int len);

void sb_void_const_ne_nonnull_literal(const void * _Nonnull __sized_by(4) __noescape p);

void sb_void_const_ne_nonnull_cast(const void * _Nonnull __sized_by((size_t)n) __noescape p, int n);

void sb_void_const_ne_nonnull_sizet(const void * _Nonnull __sized_by(n) __noescape p, size_t n);

void sb_void_const_ne_nonnull_shared_cb(const void * _Nonnull __sized_by(len) __noescape a, const int * _Nonnull __counted_by(len) __noescape b, int len);

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void sb_void_const_ne_nonnull_shared_cbon(const void * _Nonnull __sized_by(len) __noescape a, const int * _Nonnull __counted_by_or_null(len) __noescape b, int len);

// expected-warning@+1{{combining '__sized_by' with non-zero size (which cannot be null) and '_Nullable'; did you mean '__sized_by_or_null' instead?}}
void sb_void_const_ne_nullable_literal(const void * _Nullable __sized_by(4) __noescape p);

void sb_void_const_ne_nullable_cast(const void * _Nullable __sized_by((size_t)n) __noescape p, int n);

void sb_void_const_ne_nullable_sizet(const void * _Nullable __sized_by(n) __noescape p, size_t n);

void sb_void_const_ne_nullable_shared_cb(const void * _Nullable __sized_by(len) __noescape a, const int * _Nullable __counted_by(len) __noescape b, int len);

void sb_void_const_ne_nullable_shared_cbon(const void * _Nullable __sized_by(len) __noescape a, const int * _Nullable __counted_by_or_null(len) __noescape b, int len);

void sbon_void_mut_literal(void * __sized_by_or_null(4) p);

void sbon_void_mut_cast(void * __sized_by_or_null((size_t)n) p, int n);

void sbon_void_mut_sizet(void * __sized_by_or_null(n) p, size_t n);

void sbon_void_mut_shared_cb(void * __sized_by_or_null(len) a, int * __counted_by(len) b, int len);

void sbon_void_mut_shared_cbon(void * __sized_by_or_null(len) a, int * __counted_by_or_null(len) b, int len);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_literal(void * _Nonnull __sized_by_or_null(4) p);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_cast(void * _Nonnull __sized_by_or_null((size_t)n) p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_sizet(void * _Nonnull __sized_by_or_null(n) p, size_t n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_shared_cb(void * _Nonnull __sized_by_or_null(len) a, int * _Nonnull __counted_by(len) b, int len);

// expected-warning@+2{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void sbon_void_mut_nonnull_shared_cbon(void * _Nonnull __sized_by_or_null(len) a, int * _Nonnull __counted_by_or_null(len) b, int len);

void sbon_void_mut_nullable_literal(void * _Nullable __sized_by_or_null(4) p);

void sbon_void_mut_nullable_cast(void * _Nullable __sized_by_or_null((size_t)n) p, int n);

void sbon_void_mut_nullable_sizet(void * _Nullable __sized_by_or_null(n) p, size_t n);

void sbon_void_mut_nullable_shared_cb(void * _Nullable __sized_by_or_null(len) a, int * _Nullable __counted_by(len) b, int len);

void sbon_void_mut_nullable_shared_cbon(void * _Nullable __sized_by_or_null(len) a, int * _Nullable __counted_by_or_null(len) b, int len);

void sbon_void_mut_ne_literal(void * __sized_by_or_null(4) __noescape p);

void sbon_void_mut_ne_cast(void * __sized_by_or_null((size_t)n) __noescape p, int n);

void sbon_void_mut_ne_sizet(void * __sized_by_or_null(n) __noescape p, size_t n);

void sbon_void_mut_ne_shared_cb(void * __sized_by_or_null(len) __noescape a, int * __counted_by(len) __noescape b, int len);

void sbon_void_mut_ne_shared_cbon(void * __sized_by_or_null(len) __noescape a, int * __counted_by_or_null(len) __noescape b, int len);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_literal(void * _Nonnull __sized_by_or_null(4) __noescape p);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_cast(void * _Nonnull __sized_by_or_null((size_t)n) __noescape p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_sizet(void * _Nonnull __sized_by_or_null(n) __noescape p, size_t n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_shared_cb(void * _Nonnull __sized_by_or_null(len) __noescape a, int * _Nonnull __counted_by(len) __noescape b, int len);

// expected-warning@+2{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void sbon_void_mut_ne_nonnull_shared_cbon(void * _Nonnull __sized_by_or_null(len) __noescape a, int * _Nonnull __counted_by_or_null(len) __noescape b, int len);

void sbon_void_mut_ne_nullable_literal(void * _Nullable __sized_by_or_null(4) __noescape p);

void sbon_void_mut_ne_nullable_cast(void * _Nullable __sized_by_or_null((size_t)n) __noescape p, int n);

void sbon_void_mut_ne_nullable_sizet(void * _Nullable __sized_by_or_null(n) __noescape p, size_t n);

void sbon_void_mut_ne_nullable_shared_cb(void * _Nullable __sized_by_or_null(len) __noescape a, int * _Nullable __counted_by(len) __noescape b, int len);

void sbon_void_mut_ne_nullable_shared_cbon(void * _Nullable __sized_by_or_null(len) __noescape a, int * _Nullable __counted_by_or_null(len) __noescape b, int len);

void sbon_void_const_literal(const void * __sized_by_or_null(4) p);

void sbon_void_const_cast(const void * __sized_by_or_null((size_t)n) p, int n);

void sbon_void_const_sizet(const void * __sized_by_or_null(n) p, size_t n);

void sbon_void_const_shared_cb(const void * __sized_by_or_null(len) a, const int * __counted_by(len) b, int len);

void sbon_void_const_shared_cbon(const void * __sized_by_or_null(len) a, const int * __counted_by_or_null(len) b, int len);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_literal(const void * _Nonnull __sized_by_or_null(4) p);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_cast(const void * _Nonnull __sized_by_or_null((size_t)n) p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_sizet(const void * _Nonnull __sized_by_or_null(n) p, size_t n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_shared_cb(const void * _Nonnull __sized_by_or_null(len) a, const int * _Nonnull __counted_by(len) b, int len);

// expected-warning@+2{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void sbon_void_const_nonnull_shared_cbon(const void * _Nonnull __sized_by_or_null(len) a, const int * _Nonnull __counted_by_or_null(len) b, int len);

void sbon_void_const_nullable_literal(const void * _Nullable __sized_by_or_null(4) p);

void sbon_void_const_nullable_cast(const void * _Nullable __sized_by_or_null((size_t)n) p, int n);

void sbon_void_const_nullable_sizet(const void * _Nullable __sized_by_or_null(n) p, size_t n);

void sbon_void_const_nullable_shared_cb(const void * _Nullable __sized_by_or_null(len) a, const int * _Nullable __counted_by(len) b, int len);

void sbon_void_const_nullable_shared_cbon(const void * _Nullable __sized_by_or_null(len) a, const int * _Nullable __counted_by_or_null(len) b, int len);

void sbon_void_const_ne_literal(const void * __sized_by_or_null(4) __noescape p);

void sbon_void_const_ne_cast(const void * __sized_by_or_null((size_t)n) __noescape p, int n);

void sbon_void_const_ne_sizet(const void * __sized_by_or_null(n) __noescape p, size_t n);

void sbon_void_const_ne_shared_cb(const void * __sized_by_or_null(len) __noescape a, const int * __counted_by(len) __noescape b, int len);

void sbon_void_const_ne_shared_cbon(const void * __sized_by_or_null(len) __noescape a, const int * __counted_by_or_null(len) __noescape b, int len);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_literal(const void * _Nonnull __sized_by_or_null(4) __noescape p);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_cast(const void * _Nonnull __sized_by_or_null((size_t)n) __noescape p, int n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_sizet(const void * _Nonnull __sized_by_or_null(n) __noescape p, size_t n);

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_shared_cb(const void * _Nonnull __sized_by_or_null(len) __noescape a, const int * _Nonnull __counted_by(len) __noescape b, int len);

// expected-warning@+2{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void sbon_void_const_ne_nonnull_shared_cbon(const void * _Nonnull __sized_by_or_null(len) __noescape a, const int * _Nonnull __counted_by_or_null(len) __noescape b, int len);

void sbon_void_const_ne_nullable_literal(const void * _Nullable __sized_by_or_null(4) __noescape p);

void sbon_void_const_ne_nullable_cast(const void * _Nullable __sized_by_or_null((size_t)n) __noescape p, int n);

void sbon_void_const_ne_nullable_sizet(const void * _Nullable __sized_by_or_null(n) __noescape p, size_t n);

void sbon_void_const_ne_nullable_shared_cb(const void * _Nullable __sized_by_or_null(len) __noescape a, const int * _Nullable __counted_by(len) __noescape b, int len);

void sbon_void_const_ne_nullable_shared_cbon(const void * _Nullable __sized_by_or_null(len) __noescape a, const int * _Nullable __counted_by_or_null(len) __noescape b, int len);

//--- header_diagnostics.swift
// Intentionally empty: see the RUN lines.
