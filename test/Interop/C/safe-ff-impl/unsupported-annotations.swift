// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// Check the errors for the implementations. The diagnostics in test.h, which
// include remarks for the SafeFFCall wrappers of the C declarations, are
// ignored here.
// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-ignore-unrelated -enable-experimental-feature SafeForeignFunctionImpl

// Check the diagnostics in test.h. header_diagnostics.swift uses none of the C
// functions, so no wrapper is expanded.
// RUN: %target-verify-safe-ff-impl %t/header_diagnostics.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

// Checks that safe `@c @implementation` functions are rejected when the C
// function has a bounds annotation that SafeFFImpl doesn't support, on the
// result or on a parameter. Each C function also has a parameter that
// SafeFFImpl supports, `const int * __counted_by(n) __noescape q` followed by
// `int n`, which the safe `@c @implementation` takes as a `Span<CInt>`.
//
// TODO: Improve the diagnostic.
//
// Each test function is named after the unsupported annotation:
//
//   [result_]<attribute>_<pointee>_mut[_<count>]
//
// - `result`: the annotation is on the result, and the parameters are `q`,
//   `int n`, and then the annotation's count. Otherwise the annotation is on
//   the first parameter `p`, which is followed by its count, `q` and `int n`.
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`,
//   `sb` for `__sized_by` or `sbon` for `__sized_by_or_null`.
// - <pointee>: `int` or `opaque` (`struct fwd_t`, an incomplete type).
// - `mut`: the pointee is mutable.
// - <count>: `deref` for `*len`, where the count is `int *len`. Omitted for
//   `m`, where the count is `int m`.

//--- test.swift
// expected-error@+2{{cannot generate a C entry point for safe-interop '@implementation' of global function 'result_cb_int_mut_deref'; its parameters do not correspond to the generated safe wrapper}}
@c @implementation
public func result_cb_int_mut_deref(_ q: Span<CInt>, _ len: UnsafeMutablePointer<CInt>!) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: ||}}
// }}

// expected-error@+2{{cannot generate a C entry point for safe-interop '@implementation' of global function 'result_cb_opaque_mut'; its parameters do not correspond to the generated safe wrapper}}
@c @implementation
public func result_cb_opaque_mut(_ q: Span<CInt>, _ m: CInt) -> OpaquePointer! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: ||}}
// }}

// expected-error@+2{{cannot generate a C entry point for safe-interop '@implementation' of global function 'result_cbon_int_mut_deref'; its parameters do not correspond to the generated safe wrapper}}
@c @implementation
public func result_cbon_int_mut_deref(_ q: Span<CInt>, _ len: UnsafeMutablePointer<CInt>!) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: ||}}
// }}

// expected-error@+2{{cannot generate a C entry point for safe-interop '@implementation' of global function 'result_cbon_opaque_mut'; its parameters do not correspond to the generated safe wrapper}}
@c @implementation
public func result_cbon_opaque_mut(_ q: Span<CInt>, _ m: CInt) -> OpaquePointer! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: ||}}
// }}

// expected-error@+2{{cannot generate a C entry point for safe-interop '@implementation' of global function 'result_sb_int_mut'; its parameters do not correspond to the generated safe wrapper}}
@c @implementation
public func result_sb_int_mut(_ q: Span<CInt>, _ m: CInt) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: ||}}
// }}

// expected-error@+2{{cannot generate a C entry point for safe-interop '@implementation' of global function 'result_sbon_int_mut'; its parameters do not correspond to the generated safe wrapper}}
@c @implementation
public func result_sbon_int_mut(_ q: Span<CInt>, _ m: CInt) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: ||}}
// }}

// expected-error@+2{{cannot generate a C entry point for safe-interop '@implementation' of global function 'cb_int_mut_deref'; its parameters do not correspond to the generated safe wrapper}}
@c @implementation
public func cb_int_mut_deref(_ p: UnsafeMutablePointer<CInt>!, _ len: UnsafeMutablePointer<CInt>!, _ q: Span<CInt>) {}
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: ||}}
// }}

// expected-error@+2{{cannot generate a C entry point for safe-interop '@implementation' of global function 'cb_opaque_mut'; its parameters do not correspond to the generated safe wrapper}}
@c @implementation
public func cb_opaque_mut(_ p: OpaquePointer!, _ m: CInt, _ q: Span<CInt>) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: ||}}
// }}

// expected-error@+2{{cannot generate a C entry point for safe-interop '@implementation' of global function 'sb_int_mut'; its parameters do not correspond to the generated safe wrapper}}
@c @implementation
public func sb_int_mut(_ p: UnsafeMutablePointer<CInt>!, _ m: CInt, _ q: Span<CInt>) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: ||}}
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

void cb_int_mut_deref(int * __counted_by(*len) p, int *len, const int * __counted_by(n) __noescape q, int n);

void cb_opaque_mut(struct fwd_t * __counted_by(m) p, int m, const int * __counted_by(n) __noescape q, int n);

void sb_int_mut(int * __sized_by(m) p, int m, const int * __counted_by(n) __noescape q, int n);

//--- header_diagnostics.swift
// Intentionally empty: see the RUN lines.
