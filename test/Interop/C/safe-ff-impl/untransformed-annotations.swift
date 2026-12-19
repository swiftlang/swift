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

// Checks that safe `@c @implementation` functions are accepted when the C
// function has a bounds-safety annotation that SafeFFImpl leaves alone, and
// checks their generated peers. `q` is always
// `const int * __counted_by(n) __noescape q`, followed by `int n`, which the
// safe `@c @implementation` takes as a `Span<CInt>`.
//
// - `unsafe_indexable_int_const` and `result_unsafe_indexable_int_const`:
//   `__unsafe_indexable` on the first parameter `p`, or on the result.
//   `__unsafe_indexable` marks a pointer as deliberately unchecked, so it can
//   never be made safe, and the pointer stays unsafe.
// - `cb_int_const_ne_single` and `cb_int_const_ne_single_typedef`: `q` also
//   has `__single`, written together with `__counted_by(n)` or through
//   `sptr_t`, a typedef of `const int * __single`. `__counted_by` wins, so `q`
//   is still a `Span<CInt>`. Clang should probably reject the first and drop
//   the `__single` from the second (swiftlang/llvm-project#15548).

//--- test.swift
@c @implementation
public func unsafe_indexable_int_const(_ p: UnsafePointer<CInt>!, _ q: Span<CInt>) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func unsafe_indexable_int_const(_ p: UnsafePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    unsafe unsafe_indexable_int_const(p, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func result_unsafe_indexable_int_const(_ q: Span<CInt>) -> UnsafePointer<CInt>! { fatalError() }
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_unsafe_indexable_int_const(_ q: UnsafePointer<CInt>?, _ n: CInt) -> UnsafePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_unsafe_indexable_int_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_single(_ q: Span<CInt>) {}
// expected-expansion@-1:55{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_single(_ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_single(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_single_typedef(_ q: Span<CInt>) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_single_typedef(_ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: q!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_single_typedef(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

//--- test.h
#include <ptrcheck.h>
#define __noescape __attribute__((noescape))

typedef const int * __single sptr_t;

void unsafe_indexable_int_const(const int * __unsafe_indexable p, const int * __counted_by(n) __noescape q, int n);

const int * __unsafe_indexable result_unsafe_indexable_int_const(const int * __counted_by(n) __noescape q, int n);

void cb_int_const_ne_single(const int * __single __counted_by(n) __noescape q, int n);

void cb_int_const_ne_single_typedef(sptr_t __counted_by(n) __noescape q, int n);

//--- header_diagnostics.swift
// Intentionally empty: see the RUN lines.
