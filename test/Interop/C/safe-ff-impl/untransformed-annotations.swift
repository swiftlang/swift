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
// checks their generated peers. `q`, where there is one, is always
// `const int * __counted_by(n) __noescape q`, followed by `int n`, which the
// safe `@c @implementation` takes as a `Span<Cell<CInt>>`.
//
// - `unsafe_indexable_int_const` and `result_unsafe_indexable_int_const`:
//   `__unsafe_indexable` on the first parameter `p`, or on the result.
//   `__unsafe_indexable` marks a pointer as deliberately unchecked, so it can
//   never be made safe, and the pointer stays unsafe.
// - `cb_int_const_ne_single` and `cb_int_const_ne_single_typedef`: `q` also
//   has `__single`, written together with `__counted_by(n)` or through
//   `sptr_t`, a typedef of `const int * __single`. `__counted_by` wins, so `q`
//   is still a `Span<Cell<CInt>>`. Clang should probably reject the first and
//   drop the `__single` from the second (swiftlang/llvm-project#15548).
// - `single_int_const_mixed`, `single_int_const_typedef_mixed` and
//   `result_single_int_const_mixed`: `__single` on the first parameter `p`,
//   written out or through `sptr_t`, or on the result. The pointer stays as
//   imported.
// - `ended_by_int_const_mixed`, `terminated_by_int_const_mixed`,
//   `null_terminated_char_const_mixed` and the same names with `result_`:
//   `__ended_by(end)`, `__terminated_by(-1)` or `__null_terminated` on the
//   first parameter `p`, or on the result. The pointer stays as imported, and
//   so does `end`.
// - `cb_int_const_ne_lifetimebound` and `cb_int_const_ne_owner_lifetimebound`:
//   `__lifetimebound` on the counted pointer, here called `p`, or on another
//   parameter, `owner`. It doesn't change the signature.

//--- test.swift
@c @implementation
public func unsafe_indexable_int_const(_ p: UnsafePointer<CInt>!, _ q: Span<Cell<CInt>>) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func unsafe_indexable_int_const(_ p: UnsafePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    unsafe unsafe_indexable_int_const(p, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func result_unsafe_indexable_int_const(_ q: Span<Cell<CInt>>) -> UnsafePointer<CInt>! { fatalError() }
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_unsafe_indexable_int_const(_ q: UnsafePointer<CInt>?, _ n: CInt) -> UnsafePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_unsafe_indexable_int_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_single(_ q: Span<Cell<CInt>>) {}
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_single(_ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_single(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_single_typedef(_ q: Span<Cell<CInt>>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_single_typedef(_ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_single_typedef(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func single_int_const_mixed(_ p: UnsafePointer<CInt>!, _ q: Span<Cell<CInt>>) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func single_int_const_mixed(_ p: UnsafePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    unsafe single_int_const_mixed(p, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func single_int_const_typedef_mixed(_ p: UnsafePointer<CInt>!, _ q: Span<Cell<CInt>>) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func single_int_const_typedef_mixed(_ p: sptr_t?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    unsafe single_int_const_typedef_mixed(p, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func result_single_int_const_mixed(_ q: Span<Cell<CInt>>) -> UnsafePointer<CInt>! { fatalError() }
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_single_int_const_mixed(_ q: UnsafePointer<CInt>?, _ n: CInt) -> UnsafePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_single_int_const_mixed(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func ended_by_int_const_mixed(_ p: UnsafePointer<CInt>!, _ end: UnsafePointer<CInt>!, _ q: Span<Cell<CInt>>) {}
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func ended_by_int_const_mixed(_ p: UnsafePointer<CInt>?, _ end: UnsafePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    unsafe ended_by_int_const_mixed(p, end, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func terminated_by_int_const_mixed(_ p: UnsafePointer<CInt>!, _ q: Span<Cell<CInt>>) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func terminated_by_int_const_mixed(_ p: UnsafePointer<CInt>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    unsafe terminated_by_int_const_mixed(p, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func null_terminated_char_const_mixed(_ p: UnsafePointer<CChar>!, _ q: Span<Cell<CInt>>) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func null_terminated_char_const_mixed(_ p: UnsafePointer<CChar>?, _ q: UnsafePointer<CInt>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    unsafe null_terminated_char_const_mixed(p, _safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func result_ended_by_int_const_mixed(_ q: Span<Cell<CInt>>, _ end: UnsafePointer<CInt>!) -> UnsafePointer<CInt>! { fatalError() }
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_ended_by_int_const_mixed(_ q: UnsafePointer<CInt>?, _ n: CInt, _ end: UnsafePointer<CInt>?) -> UnsafePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_ended_by_int_const_mixed(_safeArg0, end)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func result_terminated_by_int_const_mixed(_ q: Span<Cell<CInt>>) -> UnsafePointer<CInt>! { fatalError() }
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_terminated_by_int_const_mixed(_ q: UnsafePointer<CInt>?, _ n: CInt) -> UnsafePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_terminated_by_int_const_mixed(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func result_null_terminated_char_const_mixed(_ q: Span<Cell<CInt>>) -> UnsafePointer<CChar>! { fatalError() }
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func result_null_terminated_char_const_mixed(_ q: UnsafePointer<CInt>?, _ n: CInt) -> UnsafePointer<CChar>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe q != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe q != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(q!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    return unsafe result_null_terminated_char_const_mixed(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_lifetimebound(_ p: Span<Cell<CInt>>) -> UnsafePointer<CInt>! { fatalError() }
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_lifetimebound(_ p: UnsafePointer<CInt>?, _ n: CInt) -> UnsafePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(p!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    return unsafe cb_int_const_ne_lifetimebound(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_owner_lifetimebound(_ p: Span<Cell<CInt>>, _ owner: UnsafeMutablePointer<CInt>!) -> UnsafeMutablePointer<CInt>! { fatalError() }
// expected-expansion@-1:157{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_owner_lifetimebound(_ p: UnsafePointer<CInt>?, _ n: CInt, _ owner: UnsafeMutablePointer<CInt>?) -> UnsafeMutablePointer<CInt>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe Span(_unsafeStart: UnsafeRawPointer(p!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: _count0) } else { Span<Swift::Cell<CInt>>() }|}}
//   expected-remark@7{{macro content: |    return unsafe cb_int_const_ne_owner_lifetimebound(_safeArg0, owner)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

//--- test.h
#include <ptrcheck.h>
#include <lifetimebound.h>
#define __noescape __attribute__((noescape))

typedef const int * __single sptr_t;

void unsafe_indexable_int_const(const int * __unsafe_indexable p, const int * __counted_by(n) __noescape q, int n);

const int * __unsafe_indexable result_unsafe_indexable_int_const(const int * __counted_by(n) __noescape q, int n);

void cb_int_const_ne_single(const int * __single __counted_by(n) __noescape q, int n);

void cb_int_const_ne_single_typedef(sptr_t __counted_by(n) __noescape q, int n);

void single_int_const_mixed(const int * __single p, const int * __counted_by(n) __noescape q, int n);

void single_int_const_typedef_mixed(sptr_t p, const int * __counted_by(n) __noescape q, int n);

const int * __single result_single_int_const_mixed(const int * __counted_by(n) __noescape q, int n);

void ended_by_int_const_mixed(const int * __ended_by(end) p, const int *end, const int * __counted_by(n) __noescape q, int n);

void terminated_by_int_const_mixed(const int * __terminated_by(-1) p, const int * __counted_by(n) __noescape q, int n);

void null_terminated_char_const_mixed(const char * __null_terminated p, const int * __counted_by(n) __noescape q, int n);

const int * __ended_by(end) result_ended_by_int_const_mixed(const int * __counted_by(n) __noescape q, int n, const int *end);

const int * __terminated_by(-1) result_terminated_by_int_const_mixed(const int * __counted_by(n) __noescape q, int n);

const char * __null_terminated result_null_terminated_char_const_mixed(const int * __counted_by(n) __noescape q, int n);

const int *cb_int_const_ne_lifetimebound(const int * __counted_by(n) __noescape p __lifetimebound, int n);

int *cb_int_const_ne_owner_lifetimebound(const int * __counted_by(n) __noescape p, int n, int *owner __lifetimebound);

//--- header_diagnostics.swift
// Intentionally empty: see the RUN lines.
