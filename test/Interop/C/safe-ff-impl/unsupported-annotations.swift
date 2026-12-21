// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// The notes point at the C declarations, so test.h is verified too.
// RUN: %target-verify-safe-ff-impl-diagnostics %t/test.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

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
//   [result_]<attribute>_<pointee>_<mut|const>[_<count>][_typedef]_mixed
//
// - `result`: the annotation is on the result, and the parameters are `q`,
//   `int n`, and then the annotation's count or `end`, if any. Otherwise the
//   annotation is on the first parameter `p`, which is followed by its count
//   or `end`, if any, and then `q` and `int n`.
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`,
//   `sb` for `__sized_by`, `sbon` for `__sized_by_or_null`, `single` for
//   `__single`, `ended_by` for `__ended_by(end)`, `terminated_by` for
//   `__terminated_by(-1)`, or `null_terminated` for `__null_terminated`.
// - <pointee>: `int`, `char`, or `opaque` (`struct fwd_t`, an incomplete type).
// - `mut` or `const`: the pointee is mutable or `const`.
// - <count>: `deref` for `*len`, where the count is `int *len`. Omitted for
//   `m`, where the count is `int m`, and for annotations without a count.
// - `typedef`: the pointer's type is `sptr_t`, a typedef of
//   `const int * __single`.
// - `mixed`: always present. The C function mixes the unsupported annotation
//   with `q`, which SafeFFImpl makes safe.

//--- test.swift
// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_cb_int_mut_deref_mixed' to a C signature}} {{children:
//   expected-note@#result_cb_int_mut_deref_mixed{{no safe-interop signature can be derived from the declaration of 'result_cb_int_mut_deref_mixed'}}
// }}
@c @implementation
public func result_cb_int_mut_deref_mixed(_ q: Span<CInt>, _ len: UnsafeMutablePointer<CInt>!) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_cb_opaque_mut_mixed' to a C signature}} {{children:
//   expected-note@#result_cb_opaque_mut_mixed{{no safe-interop signature can be derived from the declaration of 'result_cb_opaque_mut_mixed'}}
// }}
@c @implementation
public func result_cb_opaque_mut_mixed(_ q: Span<CInt>, _ m: CInt) -> OpaquePointer! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_cbon_int_mut_deref_mixed' to a C signature}} {{children:
//   expected-note@#result_cbon_int_mut_deref_mixed{{no safe-interop signature can be derived from the declaration of 'result_cbon_int_mut_deref_mixed'}}
// }}
@c @implementation
public func result_cbon_int_mut_deref_mixed(_ q: Span<CInt>, _ len: UnsafeMutablePointer<CInt>!) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_cbon_opaque_mut_mixed' to a C signature}} {{children:
//   expected-note@#result_cbon_opaque_mut_mixed{{no safe-interop signature can be derived from the declaration of 'result_cbon_opaque_mut_mixed'}}
// }}
@c @implementation
public func result_cbon_opaque_mut_mixed(_ q: Span<CInt>, _ m: CInt) -> OpaquePointer! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_sb_int_mut_mixed' to a C signature}} {{children:
//   expected-note@#result_sb_int_mut_mixed{{no safe-interop signature can be derived from the declaration of 'result_sb_int_mut_mixed'}}
// }}
@c @implementation
public func result_sb_int_mut_mixed(_ q: Span<CInt>, _ m: CInt) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_sbon_int_mut_mixed' to a C signature}} {{children:
//   expected-note@#result_sbon_int_mut_mixed{{no safe-interop signature can be derived from the declaration of 'result_sbon_int_mut_mixed'}}
// }}
@c @implementation
public func result_sbon_int_mut_mixed(_ q: Span<CInt>, _ m: CInt) -> UnsafeMutablePointer<CInt>! {
  fatalError()
}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'cb_int_mut_deref_mixed' to a C signature}} {{children:
//   expected-note@#cb_int_mut_deref_mixed{{no safe-interop signature can be derived from the declaration of 'cb_int_mut_deref_mixed'}}
// }}
@c @implementation
public func cb_int_mut_deref_mixed(_ p: UnsafeMutablePointer<CInt>!, _ len: UnsafeMutablePointer<CInt>!, _ q: Span<CInt>) {}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'cb_opaque_mut_mixed' to a C signature}} {{children:
//   expected-note@#cb_opaque_mut_mixed{{no safe-interop signature can be derived from the declaration of 'cb_opaque_mut_mixed'}}
// }}
@c @implementation
public func cb_opaque_mut_mixed(_ p: OpaquePointer!, _ m: CInt, _ q: Span<CInt>) {}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'sb_int_mut_mixed' to a C signature}} {{children:
//   expected-note@#sb_int_mut_mixed{{no safe-interop signature can be derived from the declaration of 'sb_int_mut_mixed'}}
// }}
@c @implementation
public func sb_int_mut_mixed(_ p: UnsafeMutablePointer<CInt>!, _ m: CInt, _ q: Span<CInt>) {}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'single_int_const_mixed' to a C signature}} {{children:
//   expected-note@#single_int_const_mixed{{no safe-interop signature can be derived from the declaration of 'single_int_const_mixed'}}
// }}
@c @implementation
public func single_int_const_mixed(_ p: UnsafePointer<CInt>!, _ q: Span<CInt>) {}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'ended_by_int_const_mixed' to a C signature}} {{children:
//   expected-note@#ended_by_int_const_mixed{{no safe-interop signature can be derived from the declaration of 'ended_by_int_const_mixed'}}
// }}
@c @implementation
public func ended_by_int_const_mixed(_ p: UnsafePointer<CInt>!, _ end: UnsafePointer<CInt>!, _ q: Span<CInt>) {}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'terminated_by_int_const_mixed' to a C signature}} {{children:
//   expected-note@#terminated_by_int_const_mixed{{no safe-interop signature can be derived from the declaration of 'terminated_by_int_const_mixed'}}
// }}
@c @implementation
public func terminated_by_int_const_mixed(_ p: UnsafePointer<CInt>!, _ q: Span<CInt>) {}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'null_terminated_char_const_mixed' to a C signature}} {{children:
//   expected-note@#null_terminated_char_const_mixed{{no safe-interop signature can be derived from the declaration of 'null_terminated_char_const_mixed'}}
// }}
@c @implementation
public func null_terminated_char_const_mixed(_ p: UnsafePointer<CChar>!, _ q: Span<CInt>) {}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'single_int_const_typedef_mixed' to a C signature}} {{children:
//   expected-note@#single_int_const_typedef_mixed{{no safe-interop signature can be derived from the declaration of 'single_int_const_typedef_mixed'}}
// }}
@c @implementation
public func single_int_const_typedef_mixed(_ p: UnsafePointer<CInt>!, _ q: Span<CInt>) {}

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_single_int_const_mixed' to a C signature}} {{children:
//   expected-note@#result_single_int_const_mixed{{no safe-interop signature can be derived from the declaration of 'result_single_int_const_mixed'}}
// }}
@c @implementation
public func result_single_int_const_mixed(_ q: Span<CInt>) -> UnsafePointer<CInt>! { fatalError() }

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_ended_by_int_const_mixed' to a C signature}} {{children:
//   expected-note@#result_ended_by_int_const_mixed{{no safe-interop signature can be derived from the declaration of 'result_ended_by_int_const_mixed'}}
// }}
@c @implementation
public func result_ended_by_int_const_mixed(_ q: Span<CInt>, _ end: UnsafePointer<CInt>!) -> UnsafePointer<CInt>! { fatalError() }

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_terminated_by_int_const_mixed' to a C signature}} {{children:
//   expected-note@#result_terminated_by_int_const_mixed{{no safe-interop signature can be derived from the declaration of 'result_terminated_by_int_const_mixed'}}
// }}
@c @implementation
public func result_terminated_by_int_const_mixed(_ q: Span<CInt>) -> UnsafePointer<CInt>! { fatalError() }

// expected-error@+3{{cannot lower safe-interop '@implementation' of global function 'result_null_terminated_char_const_mixed' to a C signature}} {{children:
//   expected-note@#result_null_terminated_char_const_mixed{{no safe-interop signature can be derived from the declaration of 'result_null_terminated_char_const_mixed'}}
// }}
@c @implementation
public func result_null_terminated_char_const_mixed(_ q: Span<CInt>) -> UnsafePointer<CChar>! { fatalError() }

//--- test.h
#include <ptrcheck.h>
#define __noescape __attribute__((noescape))

struct fwd_t;
typedef const int * __single sptr_t;

int * __counted_by(*len) result_cb_int_mut_deref_mixed(const int * __counted_by(n) __noescape q, int n, int *len); // #result_cb_int_mut_deref_mixed

struct fwd_t * __counted_by(m) result_cb_opaque_mut_mixed(const int * __counted_by(n) __noescape q, int n, int m); // #result_cb_opaque_mut_mixed

int * __counted_by_or_null(*len) result_cbon_int_mut_deref_mixed(const int * __counted_by(n) __noescape q, int n, int *len); // #result_cbon_int_mut_deref_mixed

struct fwd_t * __counted_by_or_null(m) result_cbon_opaque_mut_mixed(const int * __counted_by(n) __noescape q, int n, int m); // #result_cbon_opaque_mut_mixed

int * __sized_by(m) result_sb_int_mut_mixed(const int * __counted_by(n) __noescape q, int n, int m); // #result_sb_int_mut_mixed

int * __sized_by_or_null(m) result_sbon_int_mut_mixed(const int * __counted_by(n) __noescape q, int n, int m); // #result_sbon_int_mut_mixed

void cb_int_mut_deref_mixed(int * __counted_by(*len) p, int *len, const int * __counted_by(n) __noescape q, int n); // #cb_int_mut_deref_mixed

void cb_opaque_mut_mixed(struct fwd_t * __counted_by(m) p, int m, const int * __counted_by(n) __noescape q, int n); // #cb_opaque_mut_mixed

void sb_int_mut_mixed(int * __sized_by(m) p, int m, const int * __counted_by(n) __noescape q, int n); // #sb_int_mut_mixed

void single_int_const_mixed(const int * __single p, const int * __counted_by(n) __noescape q, int n); // #single_int_const_mixed

void ended_by_int_const_mixed(const int * __ended_by(end) p, const int *end, const int * __counted_by(n) __noescape q, int n); // #ended_by_int_const_mixed

void terminated_by_int_const_mixed(const int * __terminated_by(-1) p, const int * __counted_by(n) __noescape q, int n); // #terminated_by_int_const_mixed

void null_terminated_char_const_mixed(const char * __null_terminated p, const int * __counted_by(n) __noescape q, int n); // #null_terminated_char_const_mixed

void single_int_const_typedef_mixed(sptr_t p, const int * __counted_by(n) __noescape q, int n); // #single_int_const_typedef_mixed

const int * __single result_single_int_const_mixed(const int * __counted_by(n) __noescape q, int n); // #result_single_int_const_mixed

const int * __ended_by(end) result_ended_by_int_const_mixed(const int * __counted_by(n) __noescape q, int n, const int *end); // #result_ended_by_int_const_mixed

const int * __terminated_by(-1) result_terminated_by_int_const_mixed(const int * __counted_by(n) __noescape q, int n); // #result_terminated_by_int_const_mixed

const char * __null_terminated result_null_terminated_char_const_mixed(const int * __counted_by(n) __noescape q, int n); // #result_null_terminated_char_const_mixed
