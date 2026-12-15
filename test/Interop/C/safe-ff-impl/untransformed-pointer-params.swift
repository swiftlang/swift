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

// Checks that safe `@c @implementation` functions are rejected when they
// implement C functions whose interface mixes supported and unsupported
// counted_by-like parameters: the first parameter `p` is unsupported, and
// `q` is supported.
//
// TODO: Improve the diagnostic.
//
// Each test function is named after `p`'s annotation:
//
//   <attribute>_<pointee>_mut[_<count>]
//
// - <attribute>: `cb` for `__counted_by` or `sb` for `__sized_by`.
// - <pointee>: `int`, or `opaque` (`struct fwd_t`, an incomplete type).
// - `mut`: the pointee is mutable.
// - <count>: `deref` for `*len`, where the count is `int *len`. Omitted for
//   `m`, where the count is `int m`.

//--- test.swift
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
#define __sized_by(x) __attribute__((__sized_by__(x)))
#define __noescape __attribute__((noescape))

struct fwd_t;

void cb_int_mut_deref(int * __counted_by(*len) p, int *len, const int * __counted_by(n) __noescape q, int n);

void cb_opaque_mut(struct fwd_t * __counted_by(m) p, int m, const int * __counted_by(n) __noescape q, int n);

void sb_int_mut(int * __sized_by(m) p, int m, const int * __counted_by(n) __noescape q, int n);

//--- header_diagnostics.swift
// Intentionally empty: see the RUN lines.
