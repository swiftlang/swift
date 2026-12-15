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
// `@c @implementation` functions implementing C functions with a bounds
// annotation that SafeFFImpl doesn't transform, next to one that it does:
// `const int * __counted_by(n) __noescape q`, followed by `int n`.
//
// Each test function is named after the annotation that SafeFFImpl doesn't
// transform:
//
//   [result_]<attribute>_<pointee>_<mut|const>[_<count>]
//
// - `result`: the annotation is on the result. The parameters are `q`,
//   `int n`, and then the annotation's count.
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`,
//   `sb` for `__sized_by` or `sbon` for `__sized_by_or_null`.
// - <pointee>: `int` or `opaque` (`struct fwd_t`, an incomplete type).
// - `mut` or `const`: the pointee is mutable or `const`.
// - <count>: `deref` for `*len`, where the count is `int *len`. Omitted for
//   `m`, where the count is `int m`.

//--- test.swift
@c @implementation
public func result_cb_int_mut_deref(_ q: Span<CInt>, _ len: UnsafeMutablePointer<CInt>!) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_cb_int_mut_deref(_ q: UnsafePointer<CInt>?, _ n: CInt, _ len: UnsafeMutablePointer<CInt>?) -> UnsafeMutablePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_cb_int_mut_deref(_safeArg0, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func result_cb_opaque_mut(_ q: Span<CInt>, _ m: CInt) -> OpaquePointer! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_cb_opaque_mut(_ q: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) -> OpaquePointer? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_cb_opaque_mut(_safeArg0, m)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func result_cbon_int_mut_deref(_ q: Span<CInt>, _ len: UnsafeMutablePointer<CInt>!) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_cbon_int_mut_deref(_ q: UnsafePointer<CInt>?, _ n: CInt, _ len: UnsafeMutablePointer<CInt>?) -> UnsafeMutablePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_cbon_int_mut_deref(_safeArg0, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func result_cbon_opaque_mut(_ q: Span<CInt>, _ m: CInt) -> OpaquePointer! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_cbon_opaque_mut(_ q: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) -> OpaquePointer? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_cbon_opaque_mut(_safeArg0, m)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func result_sb_int_mut(_ q: Span<CInt>, _ m: CInt) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_sb_int_mut(_ q: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) -> UnsafeMutablePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_sb_int_mut(_safeArg0, m)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func result_sbon_int_mut(_ q: Span<CInt>, _ m: CInt) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_sbon_int_mut(_ q: UnsafePointer<CInt>?, _ n: CInt, _ m: CInt) -> UnsafeMutablePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_sbon_int_mut(_safeArg0, m)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))
#define __sized_by(x) __attribute__((__sized_by__(x)))
#define __sized_by_or_null(x) __attribute__((__sized_by_or_null__(x)))
#define __noescape __attribute__((noescape))

struct fwd_t;

int * __counted_by(*len) result_cb_int_mut_deref(const int * __counted_by(n) __noescape q, int n, int *len);

struct fwd_t * __counted_by(m) result_cb_opaque_mut(const int * __counted_by(n) __noescape q, int n, int m);

int * __counted_by_or_null(*len) result_cbon_int_mut_deref(const int * __counted_by(n) __noescape q, int n, int *len);

struct fwd_t * __counted_by_or_null(m) result_cbon_opaque_mut(const int * __counted_by(n) __noescape q, int n, int m);

int * __sized_by(m) result_sb_int_mut(const int * __counted_by(n) __noescape q, int n, int m);

int * __sized_by_or_null(m) result_sbon_int_mut(const int * __counted_by(n) __noescape q, int n, int m);

//--- header_diagnostics.swift
// Intentionally empty: see the RUN lines.
