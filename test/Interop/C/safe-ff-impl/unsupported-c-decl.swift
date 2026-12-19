// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// Some expected notes point at the C declarations, so test.h is verified
// too, including the SafeFFCall wrappers of the C functions that have one.
// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

// Checks the errors for `@c @implementation` functions with safe parameter
// or result types that implement C functions SafeFFImpl doesn't support,
// and, where the peer macro is expanded, that it expands to nothing.
//
// Each test function is named after its C declaration, followed for some by
// its Swift implementation's result type:
//
//   <attribute>_<pointee>_<mut|const>[_ne][_<count>][_<lifetime>]
//       [_<unnamed>][_<result>][_impl_<result>]
//
// Except for `owner_lifetimebound`, `other_unnamed`, <result> and
// `impl_<result>`, the parts describe the first parameter, which is a
// pointer.
//
// - <attribute>: `cb` for `__counted_by`, `sb` for `__sized_by`, `sbon` for
//   `__sized_by_or_null`, `single` for `__single`, `ended_by` for
//   `__ended_by(end)`, `null_terminated` for `__null_terminated`,
//   `terminated_by` for `__terminated_by(-1)`, `unsafe_indexable` for
//   `__unsafe_indexable`, or `unannotated` for none.
// - <pointee>: `int` or `char`.
// - `mut` or `const`: the pointee is mutable or `const`.
// - `ne`: the parameter is `__noescape`.
// - <count>: `deref` for `*len`, where `int *len` follows the pointer.
//   Omitted otherwise: with `cb`, `sb`, `sbon`, `unsafe_indexable` and
//   `unannotated`, `int n` follows the pointer; with `ended_by`,
//   `const int *end` does; with the others, nothing does.
// - <lifetime>: `lifetimebound` if the parameter is `__lifetimebound`, or
//   `owner_lifetimebound` if `int *owner __lifetimebound` follows `int n`.
// - <unnamed>: `unnamed` if the parameter has no name, or `other_unnamed` if
//   an unnamed `int` parameter follows `int n`.
// - <result>: `result_cb` for a `const int * __counted_by(n)` result.
//   Omitted for a `void` or an unannotated pointer result.
// - `impl_<result>`: `impl_optional_result` if the Swift implementation's
//   result type is an Optional safe type, or `impl_safe_result` if it's a
//   safe type and its parameter types are the imported ones. Omitted if the
//   result type is the one Swift imports for the C result.

//--- test.swift
@c @implementation
// expected-error@-1{{could not find imported function 'cb_int_mut_deref' matching global function 'cb_int_mut_deref'; make sure you import the module or header that declares it}}
public func cb_int_mut_deref(_ p: UnsafeMutableBufferPointer<CInt>) {}

@c @implementation
// expected-error@+1{{safe-interop '@implementation' of global function 'cb_int_const_result_cb_impl_optional_result' does not yet support a safe-interop result type 'UnsafeBufferPointer<CInt>?' (aka 'Optional<UnsafeBufferPointer<Int32>>')}}
public func cb_int_const_result_cb_impl_optional_result(_ p: UnsafeBufferPointer<CInt>) -> UnsafeBufferPointer<CInt>? {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_result_cb' has result type 'UnsafePointer<CInt>?' (aka 'Optional<UnsafePointer<Int32>>'), but the corresponding safe wrapper has result type 'UnsafeBufferPointer<CInt>' (aka 'UnsafeBufferPointer<Int32>')}} {{children:
//   expected-note@#cb_int_const_ne_result_cb-wrapper{{this safe wrapper was synthesized for the matching C declaration}}
// }}
public func cb_int_const_ne_result_cb(_ p: Span<CInt>) -> UnsafePointer<CInt>! {}

@c @implementation
// expected-error@-1{{could not find imported function 'cb_int_const_ne_lifetimebound' matching global function 'cb_int_const_ne_lifetimebound'; make sure you import the module or header that declares it}}
public func cb_int_const_ne_lifetimebound(_ p: Span<CInt>) -> UnsafePointer<CInt>! {}

@c @implementation
// expected-error@-1{{could not find imported function 'cb_int_const_ne_owner_lifetimebound' matching global function 'cb_int_const_ne_owner_lifetimebound'; make sure you import the module or header that declares it}}
public func cb_int_const_ne_owner_lifetimebound(_ p: Span<CInt>, _ owner: UnsafeMutablePointer<CInt>!) -> UnsafeMutablePointer<CInt>! {}

@c @implementation
// expected-error@-1{{could not find imported function 'sb_int_mut' matching global function 'sb_int_mut'; make sure you import the module or header that declares it}}
public func sb_int_mut(_ p: UnsafeMutableRawBufferPointer) {}

@c @implementation
// expected-error@-1{{could not find imported function 'sbon_int_mut' matching global function 'sbon_int_mut'; make sure you import the module or header that declares it}}
public func sbon_int_mut(_ p: UnsafeMutableRawBufferPointer) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'single_int_const' to a C signature}} {{children:
//   expected-note@#single_int_const{{no safe wrapper was generated for the matching C declaration}}
// }}
public func single_int_const(_ p: UnsafeBufferPointer<CInt>) {}

@c @implementation
// expected-error@-1{{could not find imported function 'ended_by_int_const' matching global function 'ended_by_int_const'; make sure you import the module or header that declares it}}
public func ended_by_int_const(_ p: UnsafeBufferPointer<CInt>) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'null_terminated_char_const' to a C signature}} {{children:
//   expected-note@#null_terminated_char_const{{no safe wrapper was generated for the matching C declaration}}
// }}
public func null_terminated_char_const(_ s: UnsafeBufferPointer<CChar>) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'terminated_by_int_const' to a C signature}} {{children:
//   expected-note@#terminated_by_int_const{{no safe wrapper was generated for the matching C declaration}}
// }}
public func terminated_by_int_const(_ p: UnsafeBufferPointer<CInt>) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'unsafe_indexable_int_const' to a C signature}} {{children:
//   expected-note@#unsafe_indexable_int_const{{no safe wrapper was generated for the matching C declaration}}
// }}
public func unsafe_indexable_int_const(_ p: UnsafeBufferPointer<CInt>, _ n: CInt) {}

@c @implementation
// expected-error@-1{{could not find imported function 'unannotated_int_const' matching global function 'unannotated_int_const'; make sure you import the module or header that declares it}}
public func unannotated_int_const(_ p: UnsafeBufferPointer<CInt>) {}

// The selector error is #95187.
@c @implementation
// expected-error@+3{{global function cannot be marked '@c' because its result type cannot be represented in C}}
// expected-note@+2{{Swift structs cannot be represented in C}}
// expected-error@+1{{selector 'unannotated_int_const_impl_safe_result::' for global function 'unannotated_int_const_impl_safe_result' not found in header; did you mean 'unannotated_int_const_impl_safe_result'?}}
public func unannotated_int_const_impl_safe_result(_ p: UnsafePointer<CInt>!, _ n: CInt) -> UnsafeBufferPointer<CInt> {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'unannotated_int_const_ne' to a C signature}} {{children:
//   expected-note@#unannotated_int_const_ne{{no safe wrapper was generated for the matching C declaration}}
// }}
public func unannotated_int_const_ne(_ p: Span<CInt>, _ n: CInt) {}

@c @implementation
// expected-error@+1{{cannot generate a C entry point for safe-interop '@implementation' of global function 'cb_int_const_ne_unnamed'; its parameters do not correspond to the generated safe wrapper}}
public func cb_int_const_ne_unnamed(_ p: Span<CInt>) {}
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: ||}}
// }}

@c @implementation
// expected-error@+1{{cannot generate a C entry point for safe-interop '@implementation' of global function 'cb_int_const_ne_other_unnamed'; its parameters do not correspond to the generated safe wrapper}}
public func cb_int_const_ne_other_unnamed(_ p: Span<CInt>, _ x: CInt) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: ||}}
// }}

//--- test.h
#include <ptrcheck.h>
#include <lifetimebound.h>

void cb_int_mut_deref(int * __counted_by(*len) p, int *len);

const int * __counted_by(n) cb_int_const_result_cb_impl_optional_result(const int * __counted_by(n) p, int n);
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_result_cb_impl_optional_result(_ p: UnsafeBufferPointer<CInt>) -> UnsafeBufferPointer<CInt> {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe UnsafeBufferPointer<CInt>(start: unsafe cb_int_const_result_cb_impl_optional_result(p.baseAddress, n), count: Int(n))|}}
//   expected-remark@5{{macro content: |}|}}
// }}

const int * __counted_by(n) cb_int_const_ne_result_cb(const int * __counted_by(n) __noescape p, int n);
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   #cb_int_const_ne_result_cb-wrapper@2
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_result_cb(_ p: Span<CInt>) -> UnsafeBufferPointer<CInt> {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe UnsafeBufferPointer<CInt>(start: unsafe cb_int_const_ne_result_cb(_pPtr.baseAddress, n), count: Int(n))|}}
//   expected-remark@11{{macro content: |}|}}
// }}

const int *cb_int_const_ne_lifetimebound(const int * __counted_by(n) __noescape p __lifetimebound, int n);

int *cb_int_const_ne_owner_lifetimebound(const int * __counted_by(n) __noescape p, int n, int *owner __lifetimebound);

void sb_int_mut(int * __sized_by(n) p, int n);

void sbon_int_mut(int * __sized_by_or_null(n) p, int n);

void single_int_const(const int * __single p); // #single_int_const

void ended_by_int_const(const int * __ended_by(end) start, const int *end);

void null_terminated_char_const(const char * __null_terminated s); // #null_terminated_char_const

void terminated_by_int_const(const int * __terminated_by(-1) p); // #terminated_by_int_const

void unsafe_indexable_int_const(const int * __unsafe_indexable p, int n); // #unsafe_indexable_int_const

void unannotated_int_const(const int *p, int n);

const int *unannotated_int_const_impl_safe_result(const int *p, int n);

void unannotated_int_const_ne(const int * __noescape p, int n); // #unannotated_int_const_ne

void cb_int_const_ne_unnamed(const int * __counted_by(n) __noescape, int n);
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_unnamed(_ _cb_int_const_ne_unnamed_param0: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _cb_int_const_ne_unnamed_param1 = CInt(exactly: _cb_int_const_ne_unnamed_param0.count)!|}}
//   expected-remark@4{{macro content: |    let __cb_int_const_ne_unnamed_param0Ptr = _cb_int_const_ne_unnamed_param0.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(_cb_int_const_ne_unnamed_param0)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_unnamed(__cb_int_const_ne_unnamed_param0Ptr.baseAddress, _cb_int_const_ne_unnamed_param1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_other_unnamed(const int * __counted_by(n) __noescape p, int n, int);
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_other_unnamed(_ _cb_int_const_ne_other_unnamed_param0: Span<CInt>, _ _cb_int_const_ne_other_unnamed_param2: CInt) {|}}
//   expected-remark@3{{macro content: |    let _cb_int_const_ne_other_unnamed_param1 = CInt(exactly: _cb_int_const_ne_other_unnamed_param0.count)!|}}
//   expected-remark@4{{macro content: |    let __cb_int_const_ne_other_unnamed_param0Ptr = _cb_int_const_ne_other_unnamed_param0.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(_cb_int_const_ne_other_unnamed_param0)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_other_unnamed(__cb_int_const_ne_other_unnamed_param0Ptr.baseAddress, _cb_int_const_ne_other_unnamed_param1, _cb_int_const_ne_other_unnamed_param2)|}}
//   expected-remark@11{{macro content: |}|}}
// }}
