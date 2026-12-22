// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// The notes point at the C declarations, so test.h is verified too.
// RUN: %target-verify-safe-ff-impl-diagnostics %t/test.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

// Checks that safe `@c @implementation` functions are rejected when the C
// function has a bounds annotation that SafeFFImpl doesn't support.
//
// TODO: Improve the diagnostic.
//
// Most test functions are named after the unsupported annotation:
//
//   [result_]<attribute>_<pointee>_<mut|const>[_ne][_<count>][_mixed]
//
// - `result`: the annotation is on the result, and the parameters are `q`,
//   `int n`, and then the annotation's count. Otherwise the annotation is on
//   the first parameter, which is followed by its count or `end`, if any.
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`,
//   `sb` for `__sized_by`, `sbon` for `__sized_by_or_null`, `single` for
//   `__single`, `ended_by` for `__ended_by(end)`, `terminated_by` for
//   `__terminated_by(-1)`, `null_terminated` for `__null_terminated`, or
//   `unsafe_indexable` for `__unsafe_indexable`. SafeFFImpl leaves the last
//   five alone, so when one is the only annotation, nothing is made safe (see
//   untransformed-annotations.swift for each next to a supported parameter).
// - <pointee>: `int`, `char`, `void`, or `opaque` (`struct fwd_t`, an
//   incomplete type).
// - `mut` or `const`: the pointee is mutable or `const`.
// - `ne`: the parameter is `__noescape`. A `__sized_by` pointer that doesn't
//   escape has no safe type unless it's `restrict` (see sized-by.swift),
//   because there's no span of cells for a byte count.
// - <count>: `deref` for `*len`, where the count is `int *len`, or `compound`
//   for `size * len`, where the counts are `int size, int len`. Omitted for a
//   plain `int` count, and for annotations without a count.
// - `mixed`: the C function also has a parameter that SafeFFImpl supports,
//   `const int * __counted_by(n) __noescape q` followed by `int n`, which the
//   safe `@c @implementation` takes as a `Span<Cell<CInt>>`. When the
//   annotation is on a parameter, they follow it and its count. Without
//   `mixed`, the C function has no other parameters, except for
//   `unsafe_indexable`, which is followed by `int n`.
//
// The test functions with an annotated result next to the pointer whose count
// it shares are named after their C declaration instead.

//--- test.swift
// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_cb_int_mut_deref_mixed' to a C signature}} {{children:
//   expected-note@#result_cb_int_mut_deref_mixed{{no safe-interop signature can be derived from the declaration of 'result_cb_int_mut_deref_mixed'}}
// }}
@c @implementation
public func result_cb_int_mut_deref_mixed(_ q: Span<Cell<CInt>>, _ len: UnsafeMutablePointer<CInt>!) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_cb_opaque_mut_mixed' to a C signature}} {{children:
//   expected-note@#result_cb_opaque_mut_mixed{{no safe-interop signature can be derived from the declaration of 'result_cb_opaque_mut_mixed'}}
// }}
@c @implementation
public func result_cb_opaque_mut_mixed(_ q: Span<Cell<CInt>>, _ m: CInt) -> OpaquePointer! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_cbon_int_mut_deref_mixed' to a C signature}} {{children:
//   expected-note@#result_cbon_int_mut_deref_mixed{{no safe-interop signature can be derived from the declaration of 'result_cbon_int_mut_deref_mixed'}}
// }}
@c @implementation
public func result_cbon_int_mut_deref_mixed(_ q: Span<Cell<CInt>>, _ len: UnsafeMutablePointer<CInt>!) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_cbon_opaque_mut_mixed' to a C signature}} {{children:
//   expected-note@#result_cbon_opaque_mut_mixed{{no safe-interop signature can be derived from the declaration of 'result_cbon_opaque_mut_mixed'}}
// }}
@c @implementation
public func result_cbon_opaque_mut_mixed(_ q: Span<Cell<CInt>>, _ m: CInt) -> OpaquePointer! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_sb_int_mut_mixed' to a C signature}} {{children:
//   expected-note@#result_sb_int_mut_mixed{{no safe-interop signature can be derived from the declaration of 'result_sb_int_mut_mixed'}}
// }}
@c @implementation
public func result_sb_int_mut_mixed(_ q: Span<Cell<CInt>>, _ m: CInt) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_sbon_int_mut_mixed' to a C signature}} {{children:
//   expected-note@#result_sbon_int_mut_mixed{{no safe-interop signature can be derived from the declaration of 'result_sbon_int_mut_mixed'}}
// }}
@c @implementation
public func result_sbon_int_mut_mixed(_ q: Span<Cell<CInt>>, _ m: CInt) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'cb_int_mut_deref_mixed' to a C signature}} {{children:
//   expected-note@#cb_int_mut_deref_mixed{{no safe-interop signature can be derived from the declaration of 'cb_int_mut_deref_mixed'}}
// }}
@c @implementation
public func cb_int_mut_deref_mixed(_ p: UnsafeMutablePointer<CInt>!, _ len: UnsafeMutablePointer<CInt>!, _ q: Span<Cell<CInt>>) {}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'cb_opaque_mut_mixed' to a C signature}} {{children:
//   expected-note@#cb_opaque_mut_mixed{{no safe-interop signature can be derived from the declaration of 'cb_opaque_mut_mixed'}}
// }}
@c @implementation
public func cb_opaque_mut_mixed(_ p: OpaquePointer!, _ m: CInt, _ q: Span<Cell<CInt>>) {}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'sb_int_mut_mixed' to a C signature}} {{children:
//   expected-note@#sb_int_mut_mixed{{no safe-interop signature can be derived from the declaration of 'sb_int_mut_mixed'}}
// }}
@c @implementation
public func sb_int_mut_mixed(_ p: UnsafeMutablePointer<CInt>!, _ m: CInt, _ q: Span<Cell<CInt>>) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'cb_int_mut_deref' to a C signature}} {{children:
//   expected-note@#cb_int_mut_deref{{no safe-interop signature can be derived from the declaration of 'cb_int_mut_deref'}}
// }}
public func cb_int_mut_deref(_ p: UnsafeMutableBufferPointer<CInt>) {}

@c @implementation
// expected-error@+1{{safe-interop '@implementation' of global function 'cb_int_const_result_cb_impl_optional_result' does not yet support a safe-interop result type 'UnsafeBufferPointer<CInt>?' (aka 'Optional<UnsafeBufferPointer<Int32>>')}}
public func cb_int_const_result_cb_impl_optional_result(_ p: UnsafeBufferPointer<CInt>) -> UnsafeBufferPointer<CInt>? {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'cb_int_const_ne_result_cb' to a C signature}} {{children:
//   expected-note@#cb_int_const_ne_result_cb{{no safe-interop signature can be derived from the declaration of 'cb_int_const_ne_result_cb'}}
// }}
public func cb_int_const_ne_result_cb(_ p: Span<Cell<CInt>>) -> UnsafePointer<CInt>! {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'sb_int_mut' to a C signature}} {{children:
//   expected-note@#sb_int_mut{{no safe-interop signature can be derived from the declaration of 'sb_int_mut'}}
// }}
public func sb_int_mut(_ p: UnsafeMutableRawBufferPointer) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'sbon_int_mut' to a C signature}} {{children:
//   expected-note@#sbon_int_mut{{no safe-interop signature can be derived from the declaration of 'sbon_int_mut'}}
// }}
public func sbon_int_mut(_ p: UnsafeMutableRawBufferPointer) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'sb_void_const_ne' to a C signature}} {{children:
//   expected-note@#sb_void_const_ne{{no safe-interop signature can be derived from the declaration of 'sb_void_const_ne'}}
// }}
public func sb_void_const_ne(_ p: RawSpan) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'sb_void_mut_ne' to a C signature}} {{children:
//   expected-note@#sb_void_mut_ne{{no safe-interop signature can be derived from the declaration of 'sb_void_mut_ne'}}
// }}
public func sb_void_mut_ne(_ p: inout MutableRawSpan) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'sb_void_const_ne_mixed' to a C signature}} {{children:
//   expected-note@#sb_void_const_ne_mixed{{no safe-interop signature can be derived from the declaration of 'sb_void_const_ne_mixed'}}
// }}
public func sb_void_const_ne_mixed(_ p: RawSpan, _ q: Span<Cell<CInt>>) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'single_int_const' to a C signature}} {{children:
//   expected-note@#single_int_const{{no safe-interop signature can be derived from the declaration of 'single_int_const'}}
// }}
public func single_int_const(_ p: UnsafeBufferPointer<CInt>) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'ended_by_int_const' to a C signature}} {{children:
//   expected-note@#ended_by_int_const{{no safe-interop signature can be derived from the declaration of 'ended_by_int_const'}}
// }}
public func ended_by_int_const(_ p: UnsafeBufferPointer<CInt>) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'null_terminated_char_const' to a C signature}} {{children:
//   expected-note@#null_terminated_char_const{{no safe-interop signature can be derived from the declaration of 'null_terminated_char_const'}}
// }}
public func null_terminated_char_const(_ s: UnsafeBufferPointer<CChar>) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'terminated_by_int_const' to a C signature}} {{children:
//   expected-note@#terminated_by_int_const{{no safe-interop signature can be derived from the declaration of 'terminated_by_int_const'}}
// }}
public func terminated_by_int_const(_ p: UnsafeBufferPointer<CInt>) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'unsafe_indexable_int_const' to a C signature}} {{children:
//   expected-note@#unsafe_indexable_int_const{{no safe-interop signature can be derived from the declaration of 'unsafe_indexable_int_const'}}
// }}
public func unsafe_indexable_int_const(_ p: UnsafeBufferPointer<CInt>, _ n: CInt) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'cb_opaque_mut' to a C signature}} {{children:
//   expected-note@#cb_opaque_mut{{no safe-interop signature can be derived from the declaration of 'cb_opaque_mut'}}
// }}
public func cb_opaque_mut(_ x: UnsafeRawBufferPointer) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'cb_opaque_mut_compound' to a C signature}} {{children:
//   expected-note@#cb_opaque_mut_compound{{no safe-interop signature can be derived from the declaration of 'cb_opaque_mut_compound'}}
// }}
public func cb_opaque_mut_compound(_ x: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'cbon_opaque_mut' to a C signature}} {{children:
//   expected-note@#cbon_opaque_mut{{no safe-interop signature can be derived from the declaration of 'cbon_opaque_mut'}}
// }}
public func cbon_opaque_mut(_ x: UnsafeRawBufferPointer) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'cbon_opaque_mut_compound' to a C signature}} {{children:
//   expected-note@#cbon_opaque_mut_compound{{no safe-interop signature can be derived from the declaration of 'cbon_opaque_mut_compound'}}
// }}
public func cbon_opaque_mut_compound(_ x: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}

//--- test.h
#include <ptrcheck.h>
#define __noescape __attribute__((noescape))

struct fwd_t;

int * __counted_by(*len) result_cb_int_mut_deref_mixed(const int * __counted_by(n) __noescape q, int n, int *len); // #result_cb_int_mut_deref_mixed

struct fwd_t * __counted_by(m) result_cb_opaque_mut_mixed(const int * __counted_by(n) __noescape q, int n, int m); // #result_cb_opaque_mut_mixed

int * __counted_by_or_null(*len) result_cbon_int_mut_deref_mixed(const int * __counted_by(n) __noescape q, int n, int *len); // #result_cbon_int_mut_deref_mixed

struct fwd_t * __counted_by_or_null(m) result_cbon_opaque_mut_mixed(const int * __counted_by(n) __noescape q, int n, int m); // #result_cbon_opaque_mut_mixed

int * __sized_by(m) result_sb_int_mut_mixed(const int * __counted_by(n) __noescape q, int n, int m); // #result_sb_int_mut_mixed

int * __sized_by_or_null(m) result_sbon_int_mut_mixed(const int * __counted_by(n) __noescape q, int n, int m); // #result_sbon_int_mut_mixed

void cb_int_mut_deref_mixed(int * __counted_by(*len) p, int *len, const int * __counted_by(n) __noescape q, int n); // #cb_int_mut_deref_mixed

void cb_opaque_mut_mixed(struct fwd_t * __counted_by(m) p, int m, const int * __counted_by(n) __noescape q, int n); // #cb_opaque_mut_mixed

void sb_int_mut_mixed(int * __sized_by(m) p, int m, const int * __counted_by(n) __noescape q, int n); // #sb_int_mut_mixed

void cb_int_mut_deref(int * __counted_by(*len) p, int *len); // #cb_int_mut_deref

const int * __counted_by(n) cb_int_const_result_cb_impl_optional_result(const int * __counted_by(n) p, int n);

const int * __counted_by(n) cb_int_const_ne_result_cb(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_result_cb

void sb_int_mut(int * __sized_by(n) p, int n); // #sb_int_mut

void sbon_int_mut(int * __sized_by_or_null(n) p, int n); // #sbon_int_mut

void sb_void_const_ne(const void * __sized_by(n) __noescape p, int n); // #sb_void_const_ne

void sb_void_mut_ne(void * __sized_by(n) __noescape p, int n); // #sb_void_mut_ne

void sb_void_const_ne_mixed(const void * __sized_by(m) __noescape p, int m, const int * __counted_by(n) __noescape q, int n); // #sb_void_const_ne_mixed

void single_int_const(const int * __single p); // #single_int_const

void ended_by_int_const(const int * __ended_by(end) start, const int *end); // #ended_by_int_const

void null_terminated_char_const(const char * __null_terminated s); // #null_terminated_char_const

void terminated_by_int_const(const int * __terminated_by(-1) p); // #terminated_by_int_const

void unsafe_indexable_int_const(const int * __unsafe_indexable p, int n); // #unsafe_indexable_int_const

// A pointer to an incomplete type is imported as `OpaquePointer`, which has no
// element type, and `__counted_by` counts elements of unknown size. So
// SafeFFImpl derives no safe signature and rejects the safe
// `@c @implementation`, whether it drops the count parameters or, like the
// `_compound` cases with a `size * len` count, keeps them. For `__sized_by`,
// which counts bytes, see the `sb_opaque_*` and `sbon_opaque_*` cases in
// sized-by.swift. The implementations here use the read-only raw type those
// cases accept for the same pointer, so treating `__counted_by` like
// `__sized_by` would turn these errors into accepted implementations.
void cb_opaque_mut(struct fwd_t *__counted_by(len) x, int len); // #cb_opaque_mut
void cb_opaque_mut_compound(struct fwd_t *__counted_by(size * len) x, int size, int len); // #cb_opaque_mut_compound
void cbon_opaque_mut(struct fwd_t *__counted_by_or_null(len) x, int len); // #cbon_opaque_mut
void cbon_opaque_mut_compound(struct fwd_t *__counted_by_or_null(size * len) x, int size, int len); // #cbon_opaque_mut_compound
