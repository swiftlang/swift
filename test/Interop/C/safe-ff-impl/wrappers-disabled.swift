// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// Check SafeFFImpl with SafeFFCall disabled (`-disable-safe-interop-wrappers`):
// a few safe `@c @implementation`s, SafeFFImpl's C entry points for them, and a
// few errors. The expected notes point at the C declarations, so test.h is
// verified too. It has no expected macro expansion remarks, so this also checks
// that SafeFFCall makes no overloads.
// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header \
// RUN:   %t/test.h -verify-additional-file %t/test.h \
// RUN:   -disable-safe-interop-wrappers \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl

// Each test function is named after its C declaration:
//
//   <attribute>_<pointee>_<mut|const>[_ne][_nullable][_literal][_result_cb]
//       [_impl_<mistake>]
//
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`,
//   `sb` for `__sized_by`, `sbon` for `__sized_by_or_null`, or `unannotated`
//   for none.
// - <pointee>: `int` or `void`.
// - `mut` or `const`: `p`'s pointee is mutable or `const`.
// - `ne`: `p` is `__noescape`.
// - `nullable`: `p` is `_Nullable`.
// - `literal`: `p`'s count is the constant `4`. Otherwise it's `int n`, which
//   follows `p`.
// - `result_cb`: the result is `const int * __counted_by(n)`. Otherwise it's
//   `void`.
// - `impl_<mistake>`: what the Swift implementation gets wrong:
//   `impl_unsafe_buffer_pointer` for that type instead of a span,
//   `impl_wrong_label` for a label, `x`, on a parameter that has none, or
//   `impl_kept_count` for an `n` parameter, which must be dropped.

//--- test.swift
@c @implementation
public func cb_int_const_ne(_ p: Span<Cell<CInt>>) {}
// expected-expansion@-1:54{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne(_ p: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(p!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_literal(_ p: Span<Cell<CInt>>) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_literal(_ p: UnsafePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(p!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_literal(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable(_ p: Span<MutableCell<CInt>>?) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable(_ p: UnsafeMutablePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<Swift::MutableCell<CInt>>? = if unsafe p != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(p!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable(_ p: UnsafeMutableRawBufferPointer?) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_impl_unsafe_buffer_pointer' parameter 1 has type 'UnsafeBufferPointer<CInt>' (aka 'UnsafeBufferPointer<Int32>'), but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cb_int_const_ne_impl_unsafe_buffer_pointer{{'cb_int_const_ne_impl_unsafe_buffer_pointer' can be implemented in Swift as '@c @implementation func cb_int_const_ne_impl_unsafe_buffer_pointer(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_impl_unsafe_buffer_pointer(_ p: UnsafeBufferPointer<CInt>) {}

@c @implementation
// expected-error@-1{{could not find imported function 'cb_int_const_ne_impl_wrong_label' matching global function 'cb_int_const_ne_impl_wrong_label(x:)'; make sure you import the module or header that declares it}}
public func cb_int_const_ne_impl_wrong_label(x p: Span<Cell<CInt>>) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'unannotated_int_const_ne' to a C signature}} {{children:
//   expected-note@#unannotated_int_const_ne{{no safe-interop signature can be derived from the declaration of 'unannotated_int_const_ne'}}
// }}
public func unannotated_int_const_ne(_ p: Span<Cell<CInt>>, _ n: CInt) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'cb_int_const_ne_result_cb' to a C signature}} {{children:
//   expected-note@#cb_int_const_ne_result_cb{{no safe-interop signature can be derived from the declaration of 'cb_int_const_ne_result_cb'}}
// }}
public func cb_int_const_ne_result_cb(_ p: Span<Cell<CInt>>) -> UnsafePointer<CInt>! {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_impl_kept_count' has 2 parameters, but the matching C declaration requires 1}} {{children:
//   expected-note@#cb_int_const_ne_impl_kept_count{{'cb_int_const_ne_impl_kept_count' can be implemented in Swift as '@c @implementation func cb_int_const_ne_impl_kept_count(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_impl_kept_count(_ p: Span<Cell<CInt>>, _ n: CInt) {}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))
#define __sized_by(x) __attribute__((__sized_by__(x)))
#define __sized_by_or_null(x) __attribute__((__sized_by_or_null__(x)))
#define __noescape __attribute__((noescape))

void cb_int_const_ne(const int * __counted_by(n) __noescape p, int n);

void cb_int_const_ne_literal(const int * __counted_by(4) __noescape p);

void cbon_int_mut_ne_nullable(int * _Nullable __counted_by_or_null(n) __noescape p, int n);

void sb_void_const(const void * __sized_by(n) p, int n);

void sbon_void_mut_nullable(void * _Nullable __sized_by_or_null(n) p, int n);

void cb_int_const_ne_impl_unsafe_buffer_pointer(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_impl_unsafe_buffer_pointer

void cb_int_const_ne_impl_wrong_label(const int * __counted_by(n) __noescape p, int n);

void unannotated_int_const_ne(const int * __noescape p, int n); // #unannotated_int_const_ne

const int * __counted_by(n) cb_int_const_ne_result_cb(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_result_cb

void cb_int_const_ne_impl_kept_count(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_impl_kept_count
