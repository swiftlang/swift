// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl

//--- test.swift
// -----------------------------------------------------------------------
// MutableSpan (__counted_by + __noescape, mutable pointer)
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_mut_ne(_ x: inout MutableSpan<CInt>) {}
// expected-expansion@-1:59{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull(_ x: inout MutableSpan<CInt>) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable(_ x: inout MutableSpan<CInt>) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// MutableSpan + __counted_by_or_null + __noescape
// -----------------------------------------------------------------------
@c @implementation
public func cbon_int_mut_ne(_ x: inout MutableSpan<CInt>) {}
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable(_ x: inout MutableSpan<CInt>?) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull(_ x: inout MutableSpan<CInt>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// UnsafeMutableBufferPointer (__counted_by, no __noescape)
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_mut(_ x: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull(_ x: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable(_ x: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable(_ x: UnsafeMutableBufferPointer<CInt>?) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Every other combination of attribute, pointee, __noescape, nullability
// and count shape.
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_mut_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:136{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_compound(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nonnull_neg(_ x: UnsafeMutablePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_nullable_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_compound(_ x: inout MutableSpan<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_compound(&_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_compound_half_shared(_ x: inout MutableSpan<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:130{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_ne_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_neg(_ x: inout MutableSpan<CInt>, _ size: CInt) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_neg(&_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_compound(_ x: inout MutableSpan<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_mut_ne_nonnull_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:138{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_mut_ne_nonnull_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nonnull_neg(_ x: inout MutableSpan<CInt>, _ size: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_mut_ne_nonnull_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_compound(_ x: inout MutableSpan<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_nullable_compound(&_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:139{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_mut_ne_nullable_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_mut_ne_nullable_neg(_ x: inout MutableSpan<CInt>, _ size: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_mut_ne_nullable_neg(&_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// A one-byte pointee maps to a typed buffer or span, unlike with `__sized_by`.
@c @implementation
public func cb_byte_mut(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:146{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nonnull(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nonnull(_ x: UnsafeMutablePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nonnull_compound(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:154{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_byte_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nonnull_neg(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nullable(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nullable(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nullable_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:155{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_nullable_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne(_ x: inout MutableSpan<CUnsignedChar>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_compound(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne_compound(&_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_mut_ne_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_neg(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne_neg(&_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nonnull(_ x: inout MutableSpan<CUnsignedChar>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nonnull(_ x: UnsafeMutablePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nonnull_compound(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_mut_ne_nonnull_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_byte_mut_ne_nonnull_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nonnull_neg(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_mut_ne_nonnull_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nullable(_ x: inout MutableSpan<CUnsignedChar>) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nullable(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nullable_compound(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne_nullable_compound(&_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:149{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_mut_ne_nullable_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_mut_ne_nullable_neg(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_mut_ne_nullable_neg(&_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut(_ x: UnsafeMutableBufferPointer<point>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nonnull(_ x: UnsafeMutableBufferPointer<point>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nonnull(_ x: UnsafeMutablePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nonnull_compound(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_struct_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nonnull_neg(_ x: UnsafeMutablePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nullable(_ x: UnsafeMutableBufferPointer<point>) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nullable(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nullable_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:149{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_nullable_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne(_ x: inout MutableSpan<point>) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_compound(_ x: inout MutableSpan<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne_compound(&_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_compound_half_shared(_ x: inout MutableSpan<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:134{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_mut_ne_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_neg(_ x: inout MutableSpan<point>, _ size: CInt) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne_neg(&_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nonnull(_ x: inout MutableSpan<point>) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nonnull(_ x: UnsafeMutablePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nonnull_compound(_ x: inout MutableSpan<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_mut_ne_nonnull_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_struct_mut_ne_nonnull_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nonnull_neg(_ x: inout MutableSpan<point>, _ size: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_mut_ne_nonnull_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nullable(_ x: inout MutableSpan<point>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nullable(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nullable_compound(_ x: inout MutableSpan<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne_nullable_compound(&_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_mut_ne_nullable_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_mut_ne_nullable_neg(_ x: inout MutableSpan<point>, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_mut_ne_nullable_neg(&_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut(_ x: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut(_ x: UnsafeMutablePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:138{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull(_ x: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull(_ x: UnsafeMutablePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_compound(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:146{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nonnull_neg(_ x: UnsafeMutablePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CInt>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CInt>?, _ size: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_nullable_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_compound(_ x: inout MutableSpan<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_compound_half_shared(_ x: inout MutableSpan<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:132{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_ne_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_neg(_ x: inout MutableSpan<CInt>, _ size: CInt) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_compound(_ x: inout MutableSpan<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nonnull_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_ne_nonnull_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nonnull_neg(_ x: inout MutableSpan<CInt>, _ size: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nonnull_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_compound(_ x: inout MutableSpan<CInt>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nullable_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<CInt>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_mut_ne_nullable_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_mut_ne_nullable_neg(_ x: inout MutableSpan<CInt>?, _ size: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CInt>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_mut_ne_nullable_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nonnull(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nonnull(_ x: UnsafeMutablePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nonnull_compound(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:156{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nonnull_neg(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nullable(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nullable(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nullable_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:158{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?, _ size: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_nullable_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne(_ x: inout MutableSpan<CUnsignedChar>) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_compound(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_ne_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_neg(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<CUnsignedChar>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nonnull(_ x: inout MutableSpan<CUnsignedChar>) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nonnull(_ x: UnsafeMutablePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nonnull_compound(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nonnull_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:150{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_ne_nonnull_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nonnull_neg(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nonnull_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nullable(_ x: inout MutableSpan<CUnsignedChar>?) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nullable(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CUnsignedChar>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nullable_compound(_ x: inout MutableSpan<CUnsignedChar>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CUnsignedChar>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nullable_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:152{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CUnsignedChar>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_mut_ne_nullable_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_mut_ne_nullable_neg(_ x: inout MutableSpan<CUnsignedChar>?, _ size: CInt) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<CUnsignedChar>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_mut_ne_nullable_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut(_ x: UnsafeMutableBufferPointer<point>) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nonnull(_ x: UnsafeMutableBufferPointer<point>) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nonnull(_ x: UnsafeMutablePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nonnull_compound(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:150{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nonnull_neg(_ x: UnsafeMutablePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nullable(_ x: UnsafeMutableBufferPointer<point>?) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nullable(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<point>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nullable_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:152{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nullable_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<point>?, _ size: CInt) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_nullable_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeMutableBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne(_ x: inout MutableSpan<point>) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_compound(_ x: inout MutableSpan<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_compound_half_shared(_ x: inout MutableSpan<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:136{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_ne_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_neg(_ x: inout MutableSpan<point>, _ size: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { MutableSpan<point>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nonnull(_ x: inout MutableSpan<point>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nonnull(_ x: UnsafeMutablePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nonnull_compound(_ x: inout MutableSpan<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nonnull_compound(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nonnull_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nonnull_compound_half_shared(_ x: UnsafeMutablePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_ne_nonnull_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nonnull_neg(_ x: inout MutableSpan<point>, _ size: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nonnull_neg(_ x: UnsafeMutablePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableSpan(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nonnull_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nullable(_ x: inout MutableSpan<point>?) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nullable(_ x: UnsafeMutablePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<point>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nullable_compound(_ x: inout MutableSpan<point>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nullable_compound(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<point>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nullable_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<point>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:146{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nullable_compound_half_shared(_ x: UnsafeMutablePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<point>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_mut_ne_nullable_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_mut_ne_nullable_neg(_ x: inout MutableSpan<point>?, _ size: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_mut_ne_nullable_neg(_ x: UnsafeMutablePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableSpan<point>? = if unsafe x != nil { unsafe MutableSpan(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_mut_ne_nullable_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
// expected-note@+1 24{{expanded from macro '__counted_by_or_null'}}
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))
#define __noescape __attribute__((noescape))
#define __sized_by(x) __attribute__((__sized_by__(x)))

// MutableSpan variants (__counted_by + __noescape, mutable pointer):
void cb_int_mut_ne(int *__counted_by(len) __noescape x, int len);
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne(_ x: inout MutableSpan<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_mut_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}
void cb_int_mut_ne_nonnull(int * _Nonnull __counted_by(len) __noescape x, int len);
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne_nonnull(_ x: inout MutableSpan<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_mut_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}
void cb_int_mut_ne_nullable(int * _Nullable __counted_by(len) __noescape x, int len);
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne_nullable(_ x: inout MutableSpan<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_mut_ne_nullable(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// MutableSpan + __counted_by_or_null + __noescape:
void cbon_int_mut_ne(int *__counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne(_ x: inout MutableSpan<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_int_mut_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}
void cbon_int_mut_ne_nullable(int * _Nullable __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne_nullable(_ x: inout MutableSpan<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_int_mut_ne_nullable(_xPtr?.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull(int * _Nonnull __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne_nonnull(_ x: inout MutableSpan<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_int_mut_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// UnsafeMutableBufferPointer variants (__counted_by, no __noescape):
void cb_int_mut(int *__counted_by(len) x, int len);
// expected-expansion@-1:50{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut(_ x: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_int_mut(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}
void cb_int_mut_nonnull(int * _Nonnull __counted_by(len) x, int len);
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_nonnull(_ x: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_int_mut_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}
void cb_int_mut_nullable(int * _Nullable __counted_by(len) x, int len);
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_nullable(_ x: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_int_mut_nullable(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// UnsafeMutableBufferPointer + __counted_by_or_null, _Nullable (no __noescape):
void cbon_int_mut_nullable(int * _Nullable __counted_by_or_null(len) x, int len);
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut_nullable(_ x: UnsafeMutableBufferPointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: unsafe x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_int_mut_nullable(x?.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// Every other combination of attribute, pointee, __noescape, nullability and
// count shape:
struct point { int x; int y; };

void cb_int_mut_compound(int *__counted_by(size * len) x, int size, int len);
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_mut_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_mut_compound_half_shared(int *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_int_mut_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_int_mut_neg(int *__counted_by(-size) x, int size);
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_mut_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_mut_nonnull_compound(int * _Nonnull __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_mut_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_mut_nonnull_compound_half_shared(int * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_int_mut_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_int_mut_nonnull_neg(int * _Nonnull __counted_by(-size) x, int size);
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_mut_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_mut_nullable_compound(int * _Nullable __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_mut_nullable_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_mut_nullable_compound_half_shared(int * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_int_mut_nullable_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_int_mut_nullable_neg(int * _Nullable __counted_by(-size) x, int size);
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_mut_nullable_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_mut_ne_compound(int *__counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne_compound(_ x: inout MutableSpan<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_mut_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_int_mut_ne_compound_half_shared(int *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:127{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne_compound_half_shared(_ x: inout MutableSpan<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_int_mut_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_int_mut_ne_neg(int *__counted_by(-size) __noescape x, int size);
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne_neg(_ x: inout MutableSpan<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_mut_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_int_mut_ne_nonnull_compound(int * _Nonnull __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne_nonnull_compound(_ x: inout MutableSpan<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_mut_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_int_mut_ne_nonnull_compound_half_shared(int * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_int_mut_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_int_mut_ne_nonnull_neg(int * _Nonnull __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne_nonnull_neg(_ x: inout MutableSpan<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_mut_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_int_mut_ne_nullable_compound(int * _Nullable __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne_nullable_compound(_ x: inout MutableSpan<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_mut_ne_nullable_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_int_mut_ne_nullable_compound_half_shared(int * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:147{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_int_mut_ne_nullable_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_int_mut_ne_nullable_neg(int * _Nullable __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_int_mut_ne_nullable_neg(_ x: inout MutableSpan<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_mut_ne_nullable_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_mut(unsigned char *__counted_by(len) x, int len);
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_byte_mut(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_byte_mut_compound(unsigned char *__counted_by(size * len) x, int size, int len);
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_mut_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_mut_compound_half_shared(unsigned char *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:124{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_byte_mut_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_byte_mut_neg(unsigned char *__counted_by(-size) x, int size);
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_mut_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_mut_nonnull(unsigned char * _Nonnull __counted_by(len) x, int len);
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut_nonnull(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_byte_mut_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_byte_mut_nonnull_compound(unsigned char * _Nonnull __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_mut_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_mut_nonnull_compound_half_shared(unsigned char * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_byte_mut_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_byte_mut_nonnull_neg(unsigned char * _Nonnull __counted_by(-size) x, int size);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_mut_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_mut_nullable(unsigned char * _Nullable __counted_by(len) x, int len);
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut_nullable(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_byte_mut_nullable(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_byte_mut_nullable_compound(unsigned char * _Nullable __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_mut_nullable_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_mut_nullable_compound_half_shared(unsigned char * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_byte_mut_nullable_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_byte_mut_nullable_neg(unsigned char * _Nullable __counted_by(-size) x, int size);
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_mut_nullable_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_mut_ne(unsigned char *__counted_by(len) __noescape x, int len);
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne(_ x: inout MutableSpan<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_byte_mut_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_byte_mut_ne_compound(unsigned char *__counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne_compound(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_mut_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_mut_ne_compound_half_shared(unsigned char *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:138{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_byte_mut_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_byte_mut_ne_neg(unsigned char *__counted_by(-size) __noescape x, int size);
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne_neg(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_mut_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_mut_ne_nonnull(unsigned char * _Nonnull __counted_by(len) __noescape x, int len);
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne_nonnull(_ x: inout MutableSpan<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_byte_mut_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_byte_mut_ne_nonnull_compound(unsigned char * _Nonnull __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne_nonnull_compound(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_mut_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_mut_ne_nonnull_compound_half_shared(unsigned char * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:156{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_byte_mut_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_byte_mut_ne_nonnull_neg(unsigned char * _Nonnull __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne_nonnull_neg(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_mut_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_mut_ne_nullable(unsigned char * _Nullable __counted_by(len) __noescape x, int len);
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne_nullable(_ x: inout MutableSpan<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_byte_mut_ne_nullable(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_byte_mut_ne_nullable_compound(unsigned char * _Nullable __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne_nullable_compound(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_mut_ne_nullable_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_mut_ne_nullable_compound_half_shared(unsigned char * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:158{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_byte_mut_ne_nullable_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_byte_mut_ne_nullable_neg(unsigned char * _Nullable __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_byte_mut_ne_nullable_neg(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_mut_ne_nullable_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_mut(struct point *__counted_by(len) x, int len);
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut(_ x: UnsafeMutableBufferPointer<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_struct_mut(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_struct_mut_compound(struct point *__counted_by(size * len) x, int size, int len);
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_mut_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_mut_compound_half_shared(struct point *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:125{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_struct_mut_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_struct_mut_neg(struct point *__counted_by(-size) x, int size);
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_mut_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_mut_nonnull(struct point * _Nonnull __counted_by(len) x, int len);
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut_nonnull(_ x: UnsafeMutableBufferPointer<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_struct_mut_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_struct_mut_nonnull_compound(struct point * _Nonnull __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_mut_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_mut_nonnull_compound_half_shared(struct point * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_struct_mut_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_struct_mut_nonnull_neg(struct point * _Nonnull __counted_by(-size) x, int size);
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_mut_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_mut_nullable(struct point * _Nullable __counted_by(len) x, int len);
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut_nullable(_ x: UnsafeMutableBufferPointer<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_struct_mut_nullable(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_struct_mut_nullable_compound(struct point * _Nullable __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_mut_nullable_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_mut_nullable_compound_half_shared(struct point * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_struct_mut_nullable_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_struct_mut_nullable_neg(struct point * _Nullable __counted_by(-size) x, int size);
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_mut_nullable_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_mut_ne(struct point *__counted_by(len) __noescape x, int len);
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne(_ x: inout MutableSpan<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_struct_mut_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_struct_mut_ne_compound(struct point *__counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne_compound(_ x: inout MutableSpan<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_mut_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_mut_ne_compound_half_shared(struct point *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:139{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne_compound_half_shared(_ x: inout MutableSpan<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_struct_mut_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_struct_mut_ne_neg(struct point *__counted_by(-size) __noescape x, int size);
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne_neg(_ x: inout MutableSpan<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_mut_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_mut_ne_nonnull(struct point * _Nonnull __counted_by(len) __noescape x, int len);
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne_nonnull(_ x: inout MutableSpan<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_struct_mut_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_struct_mut_ne_nonnull_compound(struct point * _Nonnull __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne_nonnull_compound(_ x: inout MutableSpan<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_mut_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_mut_ne_nonnull_compound_half_shared(struct point * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:157{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_struct_mut_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_struct_mut_ne_nonnull_neg(struct point * _Nonnull __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne_nonnull_neg(_ x: inout MutableSpan<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_mut_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_mut_ne_nullable(struct point * _Nullable __counted_by(len) __noescape x, int len);
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne_nullable(_ x: inout MutableSpan<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_struct_mut_ne_nullable(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_struct_mut_ne_nullable_compound(struct point * _Nullable __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:122{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne_nullable_compound(_ x: inout MutableSpan<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_mut_ne_nullable_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_mut_ne_nullable_compound_half_shared(struct point * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:159{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_struct_mut_ne_nullable_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_struct_mut_ne_nullable_neg(struct point * _Nullable __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cb_struct_mut_ne_nullable_neg(_ x: inout MutableSpan<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_mut_ne_nullable_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_int_mut(int *__counted_by_or_null(len) x, int len);
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut(_ x: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_int_mut(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cbon_int_mut_compound(int *__counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_mut_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_int_mut_compound_half_shared(int *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_int_mut_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_int_mut_neg(int *__counted_by_or_null(-size) x, int size);
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_mut_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull(int * _Nonnull __counted_by_or_null(len) x, int len);
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut_nonnull(_ x: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_int_mut_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_compound(int * _Nonnull __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_mut_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_compound_half_shared(int * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_int_mut_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_nonnull_neg(int * _Nonnull __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_mut_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_int_mut_nullable_compound(int * _Nullable __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_mut_nullable_compound(x?.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_int_mut_nullable_compound_half_shared(int * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CInt>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_int_mut_nullable_compound_half_shared(x?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_int_mut_nullable_neg(int * _Nullable __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_mut_nullable_neg(x?.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_int_mut_ne_compound(int *__counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne_compound(_ x: inout MutableSpan<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_mut_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_int_mut_ne_compound_half_shared(int *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne_compound_half_shared(_ x: inout MutableSpan<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_int_mut_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_int_mut_ne_neg(int *__counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne_neg(_ x: inout MutableSpan<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_mut_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_compound(int * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne_nonnull_compound(_ x: inout MutableSpan<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_mut_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_compound_half_shared(int * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:155{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_int_mut_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_mut_ne_nonnull_neg(int * _Nonnull __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne_nonnull_neg(_ x: inout MutableSpan<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_mut_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_int_mut_ne_nullable_compound(int * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne_nullable_compound(_ x: inout MutableSpan<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_mut_ne_nullable_compound(_xPtr?.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_int_mut_ne_nullable_compound_half_shared(int * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:157{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<CInt>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_int_mut_ne_nullable_compound_half_shared(_xPtr?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_int_mut_ne_nullable_neg(int * _Nullable __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_int_mut_ne_nullable_neg(_ x: inout MutableSpan<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_mut_ne_nullable_neg(_xPtr?.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_byte_mut(unsigned char *__counted_by_or_null(len) x, int len);
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_byte_mut(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cbon_byte_mut_compound(unsigned char *__counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_mut_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_byte_mut_compound_half_shared(unsigned char *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:134{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_byte_mut_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_byte_mut_neg(unsigned char *__counted_by_or_null(-size) x, int size);
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_mut_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_nonnull(unsigned char * _Nonnull __counted_by_or_null(len) x, int len);
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut_nonnull(_ x: UnsafeMutableBufferPointer<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_byte_mut_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_nonnull_compound(unsigned char * _Nonnull __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_mut_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_nonnull_compound_half_shared(unsigned char * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:152{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_byte_mut_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_nonnull_neg(unsigned char * _Nonnull __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_mut_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_byte_mut_nullable(unsigned char * _Nullable __counted_by_or_null(len) x, int len);
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut_nullable(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: unsafe x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_byte_mut_nullable(x?.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cbon_byte_mut_nullable_compound(unsigned char * _Nullable __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_mut_nullable_compound(x?.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_byte_mut_nullable_compound_half_shared(unsigned char * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:154{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_byte_mut_nullable_compound_half_shared(x?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_byte_mut_nullable_neg(unsigned char * _Nullable __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_mut_nullable_neg(x?.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_byte_mut_ne(unsigned char *__counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne(_ x: inout MutableSpan<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_byte_mut_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cbon_byte_mut_ne_compound(unsigned char *__counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne_compound(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_mut_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_byte_mut_ne_compound_half_shared(unsigned char *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_byte_mut_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_byte_mut_ne_neg(unsigned char *__counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne_neg(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_mut_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_ne_nonnull(unsigned char * _Nonnull __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne_nonnull(_ x: inout MutableSpan<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_byte_mut_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_ne_nonnull_compound(unsigned char * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:129{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne_nonnull_compound(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_mut_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_ne_nonnull_compound_half_shared(unsigned char * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:166{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_byte_mut_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_mut_ne_nonnull_neg(unsigned char * _Nonnull __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne_nonnull_neg(_ x: inout MutableSpan<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_mut_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_byte_mut_ne_nullable(unsigned char * _Nullable __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne_nullable(_ x: inout MutableSpan<CUnsignedChar>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_byte_mut_ne_nullable(_xPtr?.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cbon_byte_mut_ne_nullable_compound(unsigned char * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne_nullable_compound(_ x: inout MutableSpan<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_mut_ne_nullable_compound(_xPtr?.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_byte_mut_ne_nullable_compound_half_shared(unsigned char * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:168{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<CUnsignedChar>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_byte_mut_ne_nullable_compound_half_shared(_xPtr?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_byte_mut_ne_nullable_neg(unsigned char * _Nullable __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_byte_mut_ne_nullable_neg(_ x: inout MutableSpan<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_mut_ne_nullable_neg(_xPtr?.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_struct_mut(struct point *__counted_by_or_null(len) x, int len);
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut(_ x: UnsafeMutableBufferPointer<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_struct_mut(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cbon_struct_mut_compound(struct point *__counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_mut_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_struct_mut_compound_half_shared(struct point *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_struct_mut_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_struct_mut_neg(struct point *__counted_by_or_null(-size) x, int size);
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_mut_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_nonnull(struct point * _Nonnull __counted_by_or_null(len) x, int len);
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut_nonnull(_ x: UnsafeMutableBufferPointer<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_struct_mut_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_nonnull_compound(struct point * _Nonnull __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut_nonnull_compound(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_mut_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_nonnull_compound_half_shared(struct point * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:153{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut_nonnull_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_struct_mut_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_nonnull_neg(struct point * _Nonnull __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut_nonnull_neg(_ x: UnsafeMutableBufferPointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_mut_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_struct_mut_nullable(struct point * _Nullable __counted_by_or_null(len) x, int len);
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut_nullable(_ x: UnsafeMutableBufferPointer<point>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: unsafe x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_struct_mut_nullable(x?.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cbon_struct_mut_nullable_compound(struct point * _Nullable __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut_nullable_compound(_ x: UnsafeMutableBufferPointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_mut_nullable_compound(x?.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_struct_mut_nullable_compound_half_shared(struct point * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:155{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut_nullable_compound_half_shared(_ x: UnsafeMutableBufferPointer<point>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_struct_mut_nullable_compound_half_shared(x?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_struct_mut_nullable_neg(struct point * _Nullable __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_mut_nullable_neg(_ x: UnsafeMutableBufferPointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_mut_nullable_neg(x?.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_struct_mut_ne(struct point *__counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne(_ x: inout MutableSpan<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_struct_mut_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cbon_struct_mut_ne_compound(struct point *__counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne_compound(_ x: inout MutableSpan<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_mut_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_struct_mut_ne_compound_half_shared(struct point *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:149{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne_compound_half_shared(_ x: inout MutableSpan<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_struct_mut_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_struct_mut_ne_neg(struct point *__counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne_neg(_ x: inout MutableSpan<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_mut_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_ne_nonnull(struct point * _Nonnull __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne_nonnull(_ x: inout MutableSpan<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_struct_mut_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_ne_nonnull_compound(struct point * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:130{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne_nonnull_compound(_ x: inout MutableSpan<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_mut_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_ne_nonnull_compound_half_shared(struct point * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:167{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne_nonnull_compound_half_shared(_ x: inout MutableSpan<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_struct_mut_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_mut_ne_nonnull_neg(struct point * _Nonnull __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne_nonnull_neg(_ x: inout MutableSpan<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_mut_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_struct_mut_ne_nullable(struct point * _Nullable __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne_nullable(_ x: inout MutableSpan<point>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_struct_mut_ne_nullable(_xPtr?.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cbon_struct_mut_ne_nullable_compound(struct point * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:132{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne_nullable_compound(_ x: inout MutableSpan<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_mut_ne_nullable_compound(_xPtr?.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_struct_mut_ne_nullable_compound_half_shared(struct point * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:169{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne_nullable_compound_half_shared(_ x: inout MutableSpan<point>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_struct_mut_ne_nullable_compound_half_shared(_xPtr?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_struct_mut_ne_nullable_neg(struct point * _Nullable __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func cbon_struct_mut_ne_nullable_neg(_ x: inout MutableSpan<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_mut_ne_nullable_neg(_xPtr?.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}
