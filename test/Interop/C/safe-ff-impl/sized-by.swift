// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

//--- test.swift
@c @implementation
public func sb_void_mut_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_compound(_ p: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_compound_half_shared(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:138{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_compound_half_shared(_ p1: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_neg(_ p: UnsafeMutableRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_char_const_ne_nullable(_ p: RawSpan) {}
// expected-expansion@-1:55{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_char_const_ne_nullable(_ p: UnsafePointer<CChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_char_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne(_ p: RawSpan) {}
// expected-expansion@-1:48{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Every other combination of attribute, pointee, const, __noescape,
// nullability and count shape.
// -----------------------------------------------------------------------
@c @implementation
public func sb_void_mut(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull(_ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_compound(_ p: UnsafeMutableRawPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_compound_half_shared(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:146{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_compound_half_shared(_ p1: UnsafeMutableRawPointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_void_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nonnull_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nonnull_neg(_ p: UnsafeMutableRawPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_compound(_ p: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_compound_half_shared(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:147{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_compound_half_shared(_ p1: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_nullable_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_nullable_neg(_ p: UnsafeMutableRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_compound(_ p: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_compound(&_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_compound_half_shared(_ p: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:132{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_compound_half_shared(_ p1: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p1 != nil { unsafe MutableRawSpan(_unsafeStart: p1!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_mut_ne_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_neg(_ p: inout MutableRawSpan, _ size: CInt) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_neg(_ p: UnsafeMutableRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_neg(&_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull(_ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_compound(_ p: UnsafeMutableRawPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_mut_ne_nonnull_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_compound_half_shared(_ p: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_compound_half_shared(_ p1: UnsafeMutableRawPointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p1, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_void_mut_ne_nonnull_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nonnull_neg(_ p: inout MutableRawSpan, _ size: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nonnull_neg(_ p: UnsafeMutableRawPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_mut_ne_nonnull_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_compound(_ p: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_nullable_compound(&_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_compound_half_shared(_ p: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_compound_half_shared(_ p1: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p1 != nil { unsafe MutableRawSpan(_unsafeStart: p1!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_mut_ne_nullable_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_mut_ne_nullable_neg(_ p: inout MutableRawSpan, _ size: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_mut_ne_nullable_neg(_ p: UnsafeMutableRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_mut_ne_nullable_neg(&_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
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
public func sb_void_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_compound(_ p: UnsafeRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_compound_half_shared(_ p1: UnsafeRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_neg(_ p: UnsafeRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull(_ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_compound(_ p: UnsafeRawPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_compound_half_shared(_ p1: UnsafeRawPointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_void_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nonnull_neg(_ p: UnsafeRawPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_void_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_compound(_ p: UnsafeRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_compound_half_shared(_ p1: UnsafeRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_nullable_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_nullable_neg(_ p: UnsafeRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_void_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne(_ p: RawSpan) {}
// expected-expansion@-1:46{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_compound(_ p: UnsafeRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_compound_half_shared(_ p1: UnsafeRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: p1!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_neg(_ p: UnsafeRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull(_ p: RawSpan) {}
// expected-expansion@-1:54{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull(_ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_compound(_ p: UnsafeRawPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:129{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_compound_half_shared(_ p1: UnsafeRawPointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p1, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_void_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nonnull_neg(_ p: UnsafeRawPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_void_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable(_ p: RawSpan) {}
// expected-expansion@-1:55{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_compound(_ p: UnsafeRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:130{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_compound_half_shared(_ p1: UnsafeRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: p1!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_void_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_void_const_ne_nullable_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_void_const_ne_nullable_neg(_ p: UnsafeRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_void_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// A one-byte pointee maps to a raw type, not to a typed buffer or span.
@c @implementation
public func sb_byte_mut(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:63{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_compound(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_compound_half_shared(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:138{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_byte_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_neg(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_mut_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_nonnull(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_nonnull(_ p: UnsafeMutablePointer<CUnsignedChar>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_byte_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_nonnull_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_nonnull_compound(_ p: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_byte_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_nonnull_compound_half_shared(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:146{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_nonnull_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_byte_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_nonnull_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_nonnull_neg(_ p: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_byte_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_nullable(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_nullable(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_nullable_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_nullable_compound(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_nullable_compound_half_shared(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:147{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_nullable_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_byte_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_nullable_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_nullable_neg(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_mut_ne(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne_compound(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_mut_ne_compound(&_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne_compound_half_shared(_ p: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:132{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p1 != nil { unsafe MutableRawSpan(_unsafeStart: p1!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_byte_mut_ne_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne_neg(_ p: inout MutableRawSpan, _ size: CInt) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne_neg(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_mut_ne_neg(&_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne_nonnull(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne_nonnull(_ p: UnsafeMutablePointer<CUnsignedChar>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_byte_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne_nonnull_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne_nonnull_compound(_ p: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_byte_mut_ne_nonnull_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne_nonnull_compound_half_shared(_ p: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne_nonnull_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p1, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_byte_mut_ne_nonnull_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne_nonnull_neg(_ p: inout MutableRawSpan, _ size: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne_nonnull_neg(_ p: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_byte_mut_ne_nonnull_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne_nullable(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne_nullable(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne_nullable_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne_nullable_compound(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_mut_ne_nullable_compound(&_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne_nullable_compound_half_shared(_ p: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne_nullable_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p1 != nil { unsafe MutableRawSpan(_unsafeStart: p1!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_byte_mut_ne_nullable_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_mut_ne_nullable_neg(_ p: inout MutableRawSpan, _ size: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_mut_ne_nullable_neg(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_mut_ne_nullable_neg(&_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const(_ p: UnsafePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_compound(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_const_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_byte_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_neg(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_const_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_nonnull(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_nonnull(_ p: UnsafePointer<CUnsignedChar>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_byte_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_nonnull_compound(_ p: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_byte_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_nonnull_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_nonnull_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_byte_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_nonnull_neg(_ p: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_byte_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_nullable(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_nullable(_ p: UnsafePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_nullable_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_nullable_compound(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_nullable_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_nullable_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_byte_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_nullable_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_nullable_neg(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_byte_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne(_ p: RawSpan) {}
// expected-expansion@-1:46{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne(_ p: UnsafePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne_compound(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: p1!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_byte_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne_neg(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne_nonnull(_ p: RawSpan) {}
// expected-expansion@-1:54{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne_nonnull(_ p: UnsafePointer<CUnsignedChar>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_byte_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne_nonnull_compound(_ p: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_byte_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne_nonnull_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:129{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne_nonnull_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p1, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_byte_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne_nonnull_neg(_ p: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_byte_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne_nullable(_ p: RawSpan) {}
// expected-expansion@-1:55{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne_nullable(_ p: UnsafePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne_nullable_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne_nullable_compound(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne_nullable_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:130{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne_nullable_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: p1!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_byte_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_byte_const_ne_nullable_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_byte_const_ne_nullable_neg(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_byte_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// A pointer to an incomplete type is imported as `OpaquePointer`, which
// doesn't record whether the pointee is `const`, so it always maps to a
// read-only raw type.
@c @implementation
public func sb_opaque_mut(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_mut(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p1), count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_opaque_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_mut_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_nonnull(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_nonnull(_ p: OpaquePointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_opaque_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_nonnull_compound(_ p: OpaquePointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_opaque_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_nonnull_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_nonnull_compound_half_shared(_ p1: OpaquePointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p1), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_opaque_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_nonnull_neg(_ p: OpaquePointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_opaque_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_nullable(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_nullable(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_mut_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_nullable_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_nullable_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_nullable_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_nullable_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p1), count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_opaque_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_nullable_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_nullable_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne(_ p: RawSpan) {}
// expected-expansion@-1:46{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_mut_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_mut_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_opaque_mut_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_mut_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne_nonnull(_ p: RawSpan) {}
// expected-expansion@-1:54{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne_nonnull(_ p: OpaquePointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_opaque_mut_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne_nonnull_compound(_ p: OpaquePointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_opaque_mut_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne_nonnull_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:129{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne_nonnull_compound_half_shared(_ p1: OpaquePointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_opaque_mut_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne_nonnull_neg(_ p: OpaquePointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_opaque_mut_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne_nullable(_ p: RawSpan) {}
// expected-expansion@-1:55{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne_nullable(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_mut_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne_nullable_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne_nullable_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_mut_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne_nullable_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:130{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne_nullable_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_opaque_mut_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_mut_ne_nullable_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_mut_ne_nullable_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_mut_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_const_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p1), count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_opaque_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_const_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_nonnull(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_nonnull(_ p: OpaquePointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_opaque_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_nonnull_compound(_ p: OpaquePointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_opaque_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_nonnull_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_nonnull_compound_half_shared(_ p1: OpaquePointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p1), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_opaque_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_nonnull_neg(_ p: OpaquePointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sb_opaque_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_nullable(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_nullable(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_nullable_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_nullable_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_nullable_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_nullable_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p1), count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_opaque_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_nullable_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_nullable_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe sb_opaque_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_opaque_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne_nonnull(_ p: RawSpan) {}
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne_nonnull(_ p: OpaquePointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_opaque_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne_nonnull_compound(_ p: OpaquePointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_opaque_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne_nonnull_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne_nonnull_compound_half_shared(_ p1: OpaquePointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sb_opaque_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne_nonnull_neg(_ p: OpaquePointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sb_opaque_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne_nullable(_ p: RawSpan) {}
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne_nullable(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne_nullable_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne_nullable_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne_nullable_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:132{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne_nullable_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p1 != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe sb_opaque_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func sb_opaque_const_ne_nullable_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sb_opaque_const_ne_nullable_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe p != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@7{{macro content: |    sb_opaque_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// The same cases for `__sized_by_or_null`. Only a `_Nullable` pointer maps
// to an Optional.
@c @implementation
public func sbon_void_mut(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_compound(_ p: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_compound_half_shared(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_compound_half_shared(_ p1: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_neg(_ p: UnsafeMutableRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull(_ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_compound(_ p: UnsafeMutableRawPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_compound_half_shared(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_compound_half_shared(_ p1: UnsafeMutableRawPointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nonnull_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nonnull_neg(_ p: UnsafeMutableRawPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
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
public func sbon_void_mut_nullable_compound(_ p: UnsafeMutableRawBufferPointer?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_compound(_ p: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_compound_half_shared(_ p: UnsafeMutableRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:150{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_compound_half_shared(_ p1: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p1.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_nullable_neg(_ p: UnsafeMutableRawBufferPointer?, _ size: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_nullable_neg(_ p: UnsafeMutableRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:59{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_compound(_ p: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_compound_half_shared(_ p: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:134{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_compound_half_shared(_ p1: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p1 != nil { unsafe MutableRawSpan(_unsafeStart: p1!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_mut_ne_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_neg(_ p: inout MutableRawSpan, _ size: CInt) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_neg(_ p: UnsafeMutableRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull(_ p: UnsafeMutableRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_compound(_ p: UnsafeMutableRawPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nonnull_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_compound_half_shared(_ p: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_compound_half_shared(_ p1: UnsafeMutableRawPointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p1, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_mut_ne_nonnull_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nonnull_neg(_ p: inout MutableRawSpan, _ size: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nonnull_neg(_ p: UnsafeMutableRawPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nonnull_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable(_ p: inout MutableRawSpan?) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable(_ p: UnsafeMutableRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_compound(_ p: inout MutableRawSpan?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_compound(_ p: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nullable_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_compound_half_shared(_ p: inout MutableRawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_compound_half_shared(_ p1: UnsafeMutableRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p1 != nil { unsafe MutableRawSpan(_unsafeStart: p1!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_mut_ne_nullable_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_mut_ne_nullable_neg(_ p: inout MutableRawSpan?, _ size: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_mut_ne_nullable_neg(_ p: UnsafeMutableRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_mut_ne_nullable_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_compound(_ p: UnsafeRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_compound_half_shared(_ p1: UnsafeRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_neg(_ p: UnsafeRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull(_ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_compound(_ p: UnsafeRawPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_compound_half_shared(_ p1: UnsafeRawPointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nonnull_neg(_ p: UnsafeRawPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable(_ p: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_compound(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_compound(_ p: UnsafeRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_compound_half_shared(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_compound_half_shared(_ p1: UnsafeRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p1.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_nullable_neg(_ p: UnsafeRawBufferPointer?, _ size: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_nullable_neg(_ p: UnsafeRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_void_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne(_ p: RawSpan) {}
// expected-expansion@-1:48{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_compound(_ p: UnsafeRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_compound_half_shared(_ p1: UnsafeRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: p1!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_neg(_ p: UnsafeRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull(_ p: RawSpan) {}
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull(_ p: UnsafeRawPointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_compound(_ p: UnsafeRawPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_compound_half_shared(_ p1: UnsafeRawPointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p1, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nonnull_neg(_ p: UnsafeRawPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable(_ p: RawSpan?) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable(_ p: UnsafeRawPointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_compound(_ p: RawSpan?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_compound(_ p: UnsafeRawPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_compound_half_shared(_ p: RawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_compound_half_shared(_ p1: UnsafeRawPointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: p1!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_void_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_void_const_ne_nullable_neg(_ p: RawSpan?, _ size: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_void_const_ne_nullable_neg(_ p: UnsafeRawPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_void_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_compound(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_compound_half_shared(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_neg(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_mut_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_nonnull(_ p: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_nonnull(_ p: UnsafeMutablePointer<CUnsignedChar>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_nonnull_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_nonnull_compound(_ p: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_nonnull_compound_half_shared(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_nonnull_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_nonnull_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_nonnull_neg(_ p: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeMutableRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_nullable(_ p: UnsafeMutableRawBufferPointer?) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_nullable(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_nullable_compound(_ p: UnsafeMutableRawBufferPointer?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_nullable_compound(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_nullable_compound_half_shared(_ p: UnsafeMutableRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:150{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_nullable_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p1.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_nullable_neg(_ p: UnsafeMutableRawBufferPointer?, _ size: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_nullable_neg(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeMutableRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:59{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_byte_mut_ne(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne_compound(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_byte_mut_ne_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne_compound_half_shared(_ p: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:134{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p1 != nil { unsafe MutableRawSpan(_unsafeStart: p1!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_mut_ne_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne_neg(_ p: inout MutableRawSpan, _ size: CInt) {}
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne_neg(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { MutableRawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_byte_mut_ne_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne_nonnull(_ p: inout MutableRawSpan) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne_nonnull(_ p: UnsafeMutablePointer<CUnsignedChar>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_byte_mut_ne_nonnull(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne_nonnull_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne_nonnull_compound(_ p: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_byte_mut_ne_nonnull_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne_nonnull_compound_half_shared(_ p: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne_nonnull_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p1, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_mut_ne_nonnull_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne_nonnull_neg(_ p: inout MutableRawSpan, _ size: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne_nonnull_neg(_ p: UnsafeMutablePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0 = unsafe MutableRawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_byte_mut_ne_nonnull_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne_nullable(_ p: inout MutableRawSpan?) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne_nullable(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_byte_mut_ne_nullable(&_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne_nullable_compound(_ p: inout MutableRawSpan?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne_nullable_compound(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_byte_mut_ne_nullable_compound(&_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne_nullable_compound_half_shared(_ p: inout MutableRawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne_nullable_compound_half_shared(_ p1: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p1 != nil { unsafe MutableRawSpan(_unsafeStart: p1!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_mut_ne_nullable_compound_half_shared(&_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_mut_ne_nullable_neg(_ p: inout MutableRawSpan?, _ size: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_mut_ne_nullable_neg(_ p: UnsafeMutablePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    var _safeArg0: MutableRawSpan? = if unsafe p != nil { unsafe MutableRawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_byte_mut_ne_nullable_neg(&_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const(_ p: UnsafePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_compound(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_const_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_neg(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_const_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_nonnull(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_nonnull(_ p: UnsafePointer<CUnsignedChar>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_nonnull_compound(_ p: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_nonnull_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_nonnull_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p1, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_nonnull_neg(_ p: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_nullable(_ p: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_nullable(_ p: UnsafePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_nullable_compound(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_nullable_compound(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_nullable_compound_half_shared(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_nullable_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p1.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_nullable_neg(_ p: UnsafeRawBufferPointer?, _ size: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_nullable_neg(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_byte_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne(_ p: RawSpan) {}
// expected-expansion@-1:48{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne(_ p: UnsafePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_byte_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne_compound(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_byte_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: p1!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne_neg(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_byte_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne_nonnull(_ p: RawSpan) {}
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne_nonnull(_ p: UnsafePointer<CUnsignedChar>, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_byte_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne_nonnull_compound(_ p: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_byte_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne_nonnull_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne_nonnull_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p1, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne_nonnull_neg(_ p: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: p, byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_byte_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne_nullable(_ p: RawSpan?) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne_nullable(_ p: UnsafePointer<CUnsignedChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_byte_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne_nullable_compound(_ p: RawSpan?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne_nullable_compound(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_byte_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne_nullable_compound_half_shared(_ p: RawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne_nullable_compound_half_shared(_ p1: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: p1!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_byte_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_byte_const_ne_nullable_neg(_ p: RawSpan?, _ size: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_byte_const_ne_nullable_neg(_ p: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_byte_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_char_const_ne_nullable(_ p: RawSpan?) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_char_const_ne_nullable(_ p: UnsafePointer<CChar>?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: p!, byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_char_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_mut(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_mut_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p1), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_mut_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_mut_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_nonnull(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_nonnull(_ p: OpaquePointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_mut_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_nonnull_compound(_ p: OpaquePointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_mut_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_nonnull_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_nonnull_compound_half_shared(_ p1: OpaquePointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p1), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_mut_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_nonnull_neg(_ p: OpaquePointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_mut_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_nullable(_ p: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_nullable(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer($0), count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_mut_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_nullable_compound(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_nullable_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer($0), count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_mut_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_nullable_compound_half_shared(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_nullable_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p1.map { unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer($0), count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_mut_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_nullable_neg(_ p: UnsafeRawBufferPointer?, _ size: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_nullable_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer($0), count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_mut_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne(_ p: RawSpan) {}
// expected-expansion@-1:48{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_mut_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_mut_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_mut_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_mut_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne_nonnull(_ p: RawSpan) {}
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne_nonnull(_ p: OpaquePointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_opaque_mut_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne_nonnull_compound(_ p: OpaquePointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_opaque_mut_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne_nonnull_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne_nonnull_compound_half_shared(_ p1: OpaquePointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_mut_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne_nonnull_neg(_ p: OpaquePointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_opaque_mut_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne_nullable(_ p: RawSpan?) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne_nullable(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_mut_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne_nullable_compound(_ p: RawSpan?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne_nullable_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_mut_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne_nullable_compound_half_shared(_ p: RawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne_nullable_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1!), byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_mut_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_mut_ne_nullable_neg(_ p: RawSpan?, _ size: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_mut_ne_nullable_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_mut_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_const_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p1), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_const_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_nonnull(_ p: UnsafeRawBufferPointer) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_nonnull(_ p: OpaquePointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_nonnull_compound(_ p: OpaquePointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_nonnull_compound_half_shared(_ p: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_nonnull_compound_half_shared(_ p1: OpaquePointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p1), count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_nonnull_neg(_ p: OpaquePointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer(p), count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_nullable(_ p: UnsafeRawBufferPointer?) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_nullable(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer($0), count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_nullable_compound(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_nullable_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer($0), count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_nullable_compound_half_shared(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:147{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_nullable_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p1.map { unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer($0), count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_nullable_neg(_ p: UnsafeRawBufferPointer?, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_nullable_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe p.map { unsafe UnsafeRawBufferPointer(start: UnsafeRawPointer($0), count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe sbon_opaque_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne(_ p: RawSpan) {}
// expected-expansion@-1:50{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:125{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { RawSpan() }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne_nonnull(_ p: RawSpan) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne_nonnull(_ p: OpaquePointer, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(n)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_opaque_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne_nonnull_compound(_ p: OpaquePointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_opaque_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne_nonnull_compound_half_shared(_ p: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne_nonnull_compound_half_shared(_ p1: OpaquePointer, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne_nonnull_neg(_ p: OpaquePointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p), byteCount: _count0)|}}
//   expected-remark@6{{macro content: |    sbon_opaque_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne_nullable(_ p: RawSpan?) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne_nullable(_ p: OpaquePointer?, _ n: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(n) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne_nullable_compound(_ p: RawSpan?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne_nullable_compound(_ p: OpaquePointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne_nullable_compound_half_shared(_ p: RawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {}
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne_nullable_compound_half_shared(_ p1: OpaquePointer?, _ size: CInt, _ len: CInt, _ p2: UnsafeMutablePointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p1 != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p1 != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p1!), byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe p2 != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableBufferPointer(start: p2, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe sbon_opaque_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func sbon_opaque_const_ne_nullable_neg(_ p: RawSpan?, _ size: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func sbon_opaque_const_ne_nullable_neg(_ p: OpaquePointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe p != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: RawSpan? = if unsafe p != nil { unsafe RawSpan(_unsafeStart: UnsafeRawPointer(p!), byteCount: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    sbon_opaque_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

//--- test.h
#define __sized_by(x) __attribute__((__sized_by__(x)))
// expected-note@+1 48{{expanded from macro '__sized_by_or_null'}}
#define __sized_by_or_null(x) __attribute__((__sized_by_or_null__(x)))
#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __noescape __attribute__((noescape))

void sb_void_mut_compound(void *__sized_by(size * len) p, int size, int len);
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_mut_compound(p.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_void_mut_compound_half_shared(void *__sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_void_mut_compound_half_shared(p1.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_void_mut_neg(void *__sized_by(-size) p, int size);
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_mut_neg(p.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_char_const_ne_nullable(const char * _Nullable __sized_by(n) __noescape p, int n);
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_char_const_ne_nullable(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_char_const_ne_nullable(_pPtr.baseAddress?.assumingMemoryBound(to: CChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

struct fwd_t;
void sb_opaque_const_ne(const struct fwd_t * __sized_by(n) __noescape p, int n);
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_opaque_const_ne(OpaquePointer(_pPtr.baseAddress), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// Every other combination of attribute, pointee, const, __noescape,
// nullability and count shape:

void sb_void_mut(void * __sized_by(n) p, int n);
// expected-expansion@-1:47{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut(_ p: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_void_mut(p.baseAddress, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_void_mut_nonnull(void * _Nonnull __sized_by(n) p, int n);
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_nonnull(_ p: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_void_mut_nonnull(p.baseAddress!, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_void_mut_nonnull_compound(void * _Nonnull __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_nonnull_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_mut_nonnull_compound(p.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_void_mut_nonnull_compound_half_shared(void * _Nonnull __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:134{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_nonnull_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_void_mut_nonnull_compound_half_shared(p1.baseAddress!, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_void_mut_nonnull_neg(void * _Nonnull __sized_by(-size) p, int size);
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_nonnull_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_mut_nonnull_neg(p.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_void_mut_nullable(void * _Nullable __sized_by(n) p, int n);
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_nullable(_ p: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_void_mut_nullable(p.baseAddress, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_void_mut_nullable_compound(void * _Nullable __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_nullable_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_mut_nullable_compound(p.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_void_mut_nullable_compound_half_shared(void * _Nullable __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:136{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_nullable_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_void_mut_nullable_compound_half_shared(p1.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_void_mut_nullable_neg(void * _Nullable __sized_by(-size) p, int size);
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_nullable_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_mut_nullable_neg(p.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_void_mut_ne(void * __sized_by(n) __noescape p, int n);
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_void_mut_ne(_ p: inout MutableRawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_void_mut_ne(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_void_mut_ne_compound(void * __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_void_mut_ne_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_mut_ne_compound(_pPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_void_mut_ne_compound_half_shared(void * __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sb_void_mut_ne_compound_half_shared(_ p1: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_void_mut_ne_compound_half_shared(_p1Ptr.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_void_mut_ne_neg(void * __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_void_mut_ne_neg(_ p: inout MutableRawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_mut_ne_neg(_pPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_void_mut_ne_nonnull(void * _Nonnull __sized_by(n) __noescape p, int n);
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_void_mut_ne_nonnull(_ p: inout MutableRawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_void_mut_ne_nonnull(_pPtr.baseAddress!, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_void_mut_ne_nonnull_compound(void * _Nonnull __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_void_mut_ne_nonnull_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_mut_ne_nonnull_compound(_pPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_void_mut_ne_nonnull_compound_half_shared(void * _Nonnull __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sb_void_mut_ne_nonnull_compound_half_shared(_ p1: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_void_mut_ne_nonnull_compound_half_shared(_p1Ptr.baseAddress!, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_void_mut_ne_nonnull_neg(void * _Nonnull __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_void_mut_ne_nonnull_neg(_ p: inout MutableRawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_mut_ne_nonnull_neg(_pPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_void_mut_ne_nullable(void * _Nullable __sized_by(n) __noescape p, int n);
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_void_mut_ne_nullable(_ p: inout MutableRawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_void_mut_ne_nullable(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_void_mut_ne_nullable_compound(void * _Nullable __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_void_mut_ne_nullable_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_mut_ne_nullable_compound(_pPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_void_mut_ne_nullable_compound_half_shared(void * _Nullable __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:150{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sb_void_mut_ne_nullable_compound_half_shared(_ p1: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_void_mut_ne_nullable_compound_half_shared(_p1Ptr.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_void_mut_ne_nullable_neg(void * _Nullable __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_void_mut_ne_nullable_neg(_ p: inout MutableRawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_mut_ne_nullable_neg(_pPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_void_const(const void * __sized_by(n) p, int n);
// expected-expansion@-1:55{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_void_const(p.baseAddress, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_void_const_compound(const void * __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_const_compound(p.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_void_const_compound_half_shared(const void * __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:125{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_void_const_compound_half_shared(p1.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_void_const_neg(const void * __sized_by(-size) p, int size);
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_const_neg(p.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_void_const_nonnull(const void * _Nonnull __sized_by(n) p, int n);
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const_nonnull(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_void_const_nonnull(p.baseAddress!, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_void_const_nonnull_compound(const void * _Nonnull __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_const_nonnull_compound(p.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_void_const_nonnull_compound_half_shared(const void * _Nonnull __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const_nonnull_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_void_const_nonnull_compound_half_shared(p1.baseAddress!, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_void_const_nonnull_neg(const void * _Nonnull __sized_by(-size) p, int size);
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_const_nonnull_neg(p.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_void_const_nullable(const void * _Nullable __sized_by(n) p, int n);
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const_nullable(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_void_const_nullable(p.baseAddress, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_void_const_nullable_compound(const void * _Nullable __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const_nullable_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_const_nullable_compound(p.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_void_const_nullable_compound_half_shared(const void * _Nullable __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const_nullable_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_void_const_nullable_compound_half_shared(p1.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_void_const_nullable_neg(const void * _Nullable __sized_by(-size) p, int size);
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_const_nullable_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_const_nullable_neg(p.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_void_const_ne(const void * __sized_by(n) __noescape p, int n);
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_void_const_ne(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_void_const_ne_compound(const void * __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_const_ne_compound(_pPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_void_const_ne_compound_half_shared(const void * __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:139{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_void_const_ne_compound_half_shared(_p1Ptr.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_void_const_ne_neg(const void * __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_const_ne_neg(_pPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_void_const_ne_nonnull(const void * _Nonnull __sized_by(n) __noescape p, int n);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne_nonnull(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_void_const_ne_nonnull(_pPtr.baseAddress!, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_void_const_ne_nonnull_compound(const void * _Nonnull __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_const_ne_nonnull_compound(_pPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_void_const_ne_nonnull_compound_half_shared(const void * _Nonnull __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:156{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne_nonnull_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_void_const_ne_nonnull_compound_half_shared(_p1Ptr.baseAddress!, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_void_const_ne_nonnull_neg(const void * _Nonnull __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_const_ne_nonnull_neg(_pPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_void_const_ne_nullable(const void * _Nullable __sized_by(n) __noescape p, int n);
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne_nullable(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_void_const_ne_nullable(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_void_const_ne_nullable_compound(const void * _Nullable __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne_nullable_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_const_ne_nullable_compound(_pPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_void_const_ne_nullable_compound_half_shared(const void * _Nullable __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:158{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne_nullable_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_void_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_void_const_ne_nullable_compound_half_shared(_p1Ptr.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_void_const_ne_nullable_neg(const void * _Nullable __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_void_const_ne_nullable_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_void_const_ne_nullable_neg(_pPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_mut(unsigned char * __sized_by(n) p, int n);
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut(_ p: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_byte_mut(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_byte_mut_compound(unsigned char * __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_mut_compound(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_mut_compound_half_shared(unsigned char * __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:126{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_byte_mut_compound_half_shared(p1.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_byte_mut_neg(unsigned char * __sized_by(-size) p, int size);
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_mut_neg(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_mut_nonnull(unsigned char * _Nonnull __sized_by(n) p, int n);
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut_nonnull(_ p: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_byte_mut_nonnull(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_byte_mut_nonnull_compound(unsigned char * _Nonnull __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut_nonnull_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_mut_nonnull_compound(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_mut_nonnull_compound_half_shared(unsigned char * _Nonnull __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut_nonnull_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_byte_mut_nonnull_compound_half_shared(p1.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_byte_mut_nonnull_neg(unsigned char * _Nonnull __sized_by(-size) p, int size);
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut_nonnull_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_mut_nonnull_neg(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_mut_nullable(unsigned char * _Nullable __sized_by(n) p, int n);
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut_nullable(_ p: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_byte_mut_nullable(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_byte_mut_nullable_compound(unsigned char * _Nullable __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut_nullable_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_mut_nullable_compound(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_mut_nullable_compound_half_shared(unsigned char * _Nullable __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut_nullable_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_byte_mut_nullable_compound_half_shared(p1.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_byte_mut_nullable_neg(unsigned char * _Nullable __sized_by(-size) p, int size);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_mut_nullable_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_mut_nullable_neg(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_mut_ne(unsigned char * __sized_by(n) __noescape p, int n);
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_byte_mut_ne(_ p: inout MutableRawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_byte_mut_ne(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_byte_mut_ne_compound(unsigned char * __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_byte_mut_ne_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_mut_ne_compound(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_mut_ne_compound_half_shared(unsigned char * __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sb_byte_mut_ne_compound_half_shared(_ p1: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_byte_mut_ne_compound_half_shared(_p1Ptr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_byte_mut_ne_neg(unsigned char * __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_byte_mut_ne_neg(_ p: inout MutableRawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_mut_ne_neg(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_mut_ne_nonnull(unsigned char * _Nonnull __sized_by(n) __noescape p, int n);
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_byte_mut_ne_nonnull(_ p: inout MutableRawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_byte_mut_ne_nonnull(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_byte_mut_ne_nonnull_compound(unsigned char * _Nonnull __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_byte_mut_ne_nonnull_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_mut_ne_nonnull_compound(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_mut_ne_nonnull_compound_half_shared(unsigned char * _Nonnull __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:157{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sb_byte_mut_ne_nonnull_compound_half_shared(_ p1: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_byte_mut_ne_nonnull_compound_half_shared(_p1Ptr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_byte_mut_ne_nonnull_neg(unsigned char * _Nonnull __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_byte_mut_ne_nonnull_neg(_ p: inout MutableRawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_mut_ne_nonnull_neg(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_mut_ne_nullable(unsigned char * _Nullable __sized_by(n) __noescape p, int n);
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_byte_mut_ne_nullable(_ p: inout MutableRawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_byte_mut_ne_nullable(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_byte_mut_ne_nullable_compound(unsigned char * _Nullable __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_byte_mut_ne_nullable_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_mut_ne_nullable_compound(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_mut_ne_nullable_compound_half_shared(unsigned char * _Nullable __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:159{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sb_byte_mut_ne_nullable_compound_half_shared(_ p1: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_byte_mut_ne_nullable_compound_half_shared(_p1Ptr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_byte_mut_ne_nullable_neg(unsigned char * _Nullable __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sb_byte_mut_ne_nullable_neg(_ p: inout MutableRawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_mut_ne_nullable_neg(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_const(const unsigned char * __sized_by(n) p, int n);
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_byte_const(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_byte_const_compound(const unsigned char * __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_const_compound(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_const_compound_half_shared(const unsigned char * __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:134{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_byte_const_compound_half_shared(p1.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_byte_const_neg(const unsigned char * __sized_by(-size) p, int size);
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_const_neg(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_const_nonnull(const unsigned char * _Nonnull __sized_by(n) p, int n);
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const_nonnull(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_byte_const_nonnull(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_byte_const_nonnull_compound(const unsigned char * _Nonnull __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_const_nonnull_compound(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_const_nonnull_compound_half_shared(const unsigned char * _Nonnull __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:151{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const_nonnull_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_byte_const_nonnull_compound_half_shared(p1.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_byte_const_nonnull_neg(const unsigned char * _Nonnull __sized_by(-size) p, int size);
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_const_nonnull_neg(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_const_nullable(const unsigned char * _Nullable __sized_by(n) p, int n);
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const_nullable(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_byte_const_nullable(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_byte_const_nullable_compound(const unsigned char * _Nullable __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const_nullable_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_const_nullable_compound(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_const_nullable_compound_half_shared(const unsigned char * _Nullable __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:153{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const_nullable_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_byte_const_nullable_compound_half_shared(p1.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_byte_const_nullable_neg(const unsigned char * _Nullable __sized_by(-size) p, int size);
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_byte_const_nullable_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_byte_const_nullable_neg(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_const_ne(const unsigned char * __sized_by(n) __noescape p, int n);
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_byte_const_ne(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_byte_const_ne_compound(const unsigned char * __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_const_ne_compound(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_const_ne_compound_half_shared(const unsigned char * __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:148{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_byte_const_ne_compound_half_shared(_p1Ptr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_byte_const_ne_neg(const unsigned char * __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_const_ne_neg(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_const_ne_nonnull(const unsigned char * _Nonnull __sized_by(n) __noescape p, int n);
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_nonnull(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_byte_const_ne_nonnull(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_byte_const_ne_nonnull_compound(const unsigned char * _Nonnull __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:125{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_const_ne_nonnull_compound(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_const_ne_nonnull_compound_half_shared(const unsigned char * _Nonnull __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:165{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_nonnull_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_byte_const_ne_nonnull_compound_half_shared(_p1Ptr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_byte_const_ne_nonnull_neg(const unsigned char * _Nonnull __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_const_ne_nonnull_neg(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_const_ne_nullable(const unsigned char * _Nullable __sized_by(n) __noescape p, int n);
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_nullable(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_byte_const_ne_nullable(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_byte_const_ne_nullable_compound(const unsigned char * _Nullable __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:127{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_nullable_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_const_ne_nullable_compound(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_byte_const_ne_nullable_compound_half_shared(const unsigned char * _Nullable __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:167{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_nullable_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_byte_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_byte_const_ne_nullable_compound_half_shared(_p1Ptr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_byte_const_ne_nullable_neg(const unsigned char * _Nullable __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_nullable_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_byte_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_byte_const_ne_nullable_neg(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_mut(struct fwd_t * __sized_by(n) p, int n);
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_opaque_mut(OpaquePointer(p.baseAddress), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_opaque_mut_compound(struct fwd_t * __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_mut_compound(OpaquePointer(p.baseAddress), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_mut_compound_half_shared(struct fwd_t * __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:127{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_opaque_mut_compound_half_shared(OpaquePointer(p1.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_opaque_mut_neg(struct fwd_t * __sized_by(-size) p, int size);
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_mut_neg(OpaquePointer(p.baseAddress), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_mut_nonnull(struct fwd_t * _Nonnull __sized_by(n) p, int n);
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_nonnull(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_opaque_mut_nonnull(OpaquePointer(p.baseAddress!), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_opaque_mut_nonnull_compound(struct fwd_t * _Nonnull __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_mut_nonnull_compound(OpaquePointer(p.baseAddress!), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_mut_nonnull_compound_half_shared(struct fwd_t * _Nonnull __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_nonnull_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_opaque_mut_nonnull_compound_half_shared(OpaquePointer(p1.baseAddress!), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_opaque_mut_nonnull_neg(struct fwd_t * _Nonnull __sized_by(-size) p, int size);
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_mut_nonnull_neg(OpaquePointer(p.baseAddress!), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_mut_nullable(struct fwd_t * _Nullable __sized_by(n) p, int n);
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_nullable(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_opaque_mut_nullable(OpaquePointer(p.baseAddress), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_opaque_mut_nullable_compound(struct fwd_t * _Nullable __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_nullable_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_mut_nullable_compound(OpaquePointer(p.baseAddress), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_mut_nullable_compound_half_shared(struct fwd_t * _Nullable __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:146{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_nullable_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_opaque_mut_nullable_compound_half_shared(OpaquePointer(p1.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_opaque_mut_nullable_neg(struct fwd_t * _Nullable __sized_by(-size) p, int size);
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_nullable_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_mut_nullable_neg(OpaquePointer(p.baseAddress), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_mut_ne(struct fwd_t * __sized_by(n) __noescape p, int n);
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_opaque_mut_ne(OpaquePointer(_pPtr.baseAddress), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_compound(struct fwd_t * __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_mut_ne_compound(OpaquePointer(_pPtr.baseAddress), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_compound_half_shared(struct fwd_t * __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_opaque_mut_ne_compound_half_shared(OpaquePointer(_p1Ptr.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_neg(struct fwd_t * __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_mut_ne_neg(OpaquePointer(_pPtr.baseAddress), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_nonnull(struct fwd_t * _Nonnull __sized_by(n) __noescape p, int n);
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_nonnull(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_opaque_mut_ne_nonnull(OpaquePointer(_pPtr.baseAddress!), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_nonnull_compound(struct fwd_t * _Nonnull __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_mut_ne_nonnull_compound(OpaquePointer(_pPtr.baseAddress!), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_nonnull_compound_half_shared(struct fwd_t * _Nonnull __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:158{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_nonnull_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_opaque_mut_ne_nonnull_compound_half_shared(OpaquePointer(_p1Ptr.baseAddress!), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_nonnull_neg(struct fwd_t * _Nonnull __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_mut_ne_nonnull_neg(OpaquePointer(_pPtr.baseAddress!), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_nullable(struct fwd_t * _Nullable __sized_by(n) __noescape p, int n);
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_nullable(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_opaque_mut_ne_nullable(OpaquePointer(_pPtr.baseAddress), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_nullable_compound(struct fwd_t * _Nullable __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_nullable_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_mut_ne_nullable_compound(OpaquePointer(_pPtr.baseAddress), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_nullable_compound_half_shared(struct fwd_t * _Nullable __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:160{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_nullable_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_opaque_mut_ne_nullable_compound_half_shared(OpaquePointer(_p1Ptr.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_nullable_neg(struct fwd_t * _Nullable __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_nullable_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_mut_ne_nullable_neg(OpaquePointer(_pPtr.baseAddress), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_const(const struct fwd_t * __sized_by(n) p, int n);
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_opaque_const(OpaquePointer(p.baseAddress), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_opaque_const_compound(const struct fwd_t * __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_const_compound(OpaquePointer(p.baseAddress), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_const_compound_half_shared(const struct fwd_t * __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_opaque_const_compound_half_shared(OpaquePointer(p1.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_opaque_const_neg(const struct fwd_t * __sized_by(-size) p, int size);
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_const_neg(OpaquePointer(p.baseAddress), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_const_nonnull(const struct fwd_t * _Nonnull __sized_by(n) p, int n);
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const_nonnull(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_opaque_const_nonnull(OpaquePointer(p.baseAddress!), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_opaque_const_nonnull_compound(const struct fwd_t * _Nonnull __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_const_nonnull_compound(OpaquePointer(p.baseAddress!), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_const_nonnull_compound_half_shared(const struct fwd_t * _Nonnull __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:152{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const_nonnull_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_opaque_const_nonnull_compound_half_shared(OpaquePointer(p1.baseAddress!), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_opaque_const_nonnull_neg(const struct fwd_t * _Nonnull __sized_by(-size) p, int size);
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_const_nonnull_neg(OpaquePointer(p.baseAddress!), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_const_nullable(const struct fwd_t * _Nullable __sized_by(n) p, int n);
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const_nullable(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_opaque_const_nullable(OpaquePointer(p.baseAddress), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_opaque_const_nullable_compound(const struct fwd_t * _Nullable __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const_nullable_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_const_nullable_compound(OpaquePointer(p.baseAddress), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_const_nullable_compound_half_shared(const struct fwd_t * _Nullable __sized_by(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:154{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const_nullable_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sb_opaque_const_nullable_compound_half_shared(OpaquePointer(p1.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sb_opaque_const_nullable_neg(const struct fwd_t * _Nullable __sized_by(-size) p, int size);
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_const_nullable_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_opaque_const_nullable_neg(OpaquePointer(p.baseAddress), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_opaque_const_ne_compound(const struct fwd_t * __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_const_ne_compound(OpaquePointer(_pPtr.baseAddress), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_const_ne_compound_half_shared(const struct fwd_t * __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:149{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_opaque_const_ne_compound_half_shared(OpaquePointer(_p1Ptr.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_opaque_const_ne_neg(const struct fwd_t * __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_const_ne_neg(OpaquePointer(_pPtr.baseAddress), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_const_ne_nonnull(const struct fwd_t * _Nonnull __sized_by(n) __noescape p, int n);
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne_nonnull(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_opaque_const_ne_nonnull(OpaquePointer(_pPtr.baseAddress!), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_opaque_const_ne_nonnull_compound(const struct fwd_t * _Nonnull __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:126{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_const_ne_nonnull_compound(OpaquePointer(_pPtr.baseAddress!), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_const_ne_nonnull_compound_half_shared(const struct fwd_t * _Nonnull __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:166{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne_nonnull_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_opaque_const_ne_nonnull_compound_half_shared(OpaquePointer(_p1Ptr.baseAddress!), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_opaque_const_ne_nonnull_neg(const struct fwd_t * _Nonnull __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_const_ne_nonnull_neg(OpaquePointer(_pPtr.baseAddress!), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_const_ne_nullable(const struct fwd_t * _Nullable __sized_by(n) __noescape p, int n);
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne_nullable(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_opaque_const_ne_nullable(OpaquePointer(_pPtr.baseAddress), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_opaque_const_ne_nullable_compound(const struct fwd_t * _Nullable __sized_by(size * len) __noescape p, int size, int len);
// expected-expansion@-1:128{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne_nullable_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_const_ne_nullable_compound(OpaquePointer(_pPtr.baseAddress), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sb_opaque_const_ne_nullable_compound_half_shared(const struct fwd_t * _Nullable __sized_by(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:168{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne_nullable_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sb_opaque_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sb_opaque_const_ne_nullable_compound_half_shared(OpaquePointer(_p1Ptr.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sb_opaque_const_ne_nullable_neg(const struct fwd_t * _Nullable __sized_by(-size) __noescape p, int size);
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_const_ne_nullable_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_opaque_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sb_opaque_const_ne_nullable_neg(OpaquePointer(_pPtr.baseAddress), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_void_mut(void * __sized_by_or_null(n) p, int n);
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut(_ p: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_void_mut(p.baseAddress, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_void_mut_compound(void *__sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_mut_compound(p.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_void_mut_compound_half_shared(void *__sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:126{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_void_mut_compound_half_shared(p1.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_void_mut_neg(void *__sized_by_or_null(-size) p, int size);
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_mut_neg(p.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull(void * _Nonnull __sized_by_or_null(n) p, int n);
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut_nonnull(_ p: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_void_mut_nonnull(p.baseAddress!, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_compound(void * _Nonnull __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut_nonnull_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_mut_nonnull_compound(p.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_compound_half_shared(void * _Nonnull __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut_nonnull_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_void_mut_nonnull_compound_half_shared(p1.baseAddress!, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_nonnull_neg(void * _Nonnull __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut_nonnull_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_mut_nonnull_neg(p.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_void_mut_nullable(void * _Nullable __sized_by_or_null(n) p, int n);
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut_nullable(_ p: UnsafeMutableRawBufferPointer?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: unsafe p?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_void_mut_nullable(p?.baseAddress, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_void_mut_nullable_compound(void * _Nullable __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut_nullable_compound(_ p: UnsafeMutableRawBufferPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_mut_nullable_compound(p?.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_void_mut_nullable_compound_half_shared(void * _Nullable __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:146{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut_nullable_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = unsafe p1?.count, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_void_mut_nullable_compound_half_shared(p1?.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_void_mut_nullable_neg(void * _Nullable __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_mut_nullable_neg(_ p: UnsafeMutableRawBufferPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_mut_nullable_neg(p?.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_void_mut_ne(void * __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_void_mut_ne(_ p: inout MutableRawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_void_mut_ne(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_void_mut_ne_compound(void * __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_void_mut_ne_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_mut_ne_compound(_pPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_void_mut_ne_compound_half_shared(void * __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sbon_void_mut_ne_compound_half_shared(_ p1: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_void_mut_ne_compound_half_shared(_p1Ptr.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_void_mut_ne_neg(void * __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_void_mut_ne_neg(_ p: inout MutableRawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_mut_ne_neg(_pPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull(void * _Nonnull __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_void_mut_ne_nonnull(_ p: inout MutableRawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_void_mut_ne_nonnull(_pPtr.baseAddress!, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_compound(void * _Nonnull __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_void_mut_ne_nonnull_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_mut_ne_nonnull_compound(_pPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_compound_half_shared(void * _Nonnull __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:158{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sbon_void_mut_ne_nonnull_compound_half_shared(_ p1: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_void_mut_ne_nonnull_compound_half_shared(_p1Ptr.baseAddress!, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_mut_ne_nonnull_neg(void * _Nonnull __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_void_mut_ne_nonnull_neg(_ p: inout MutableRawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_mut_ne_nonnull_neg(_pPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_void_mut_ne_nullable(void * _Nullable __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_void_mut_ne_nullable(_ p: inout MutableRawSpan?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p?.byteCount ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p?.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_void_mut_ne_nullable(_pPtr?.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_void_mut_ne_nullable_compound(void * _Nullable __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_void_mut_ne_nullable_compound(_ p: inout MutableRawSpan?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_mut_ne_nullable_compound(_pPtr?.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_void_mut_ne_nullable_compound_half_shared(void * _Nullable __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:160{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sbon_void_mut_ne_nullable_compound_half_shared(_ p1: inout MutableRawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = p1?.byteCount, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1?.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_void_mut_ne_nullable_compound_half_shared(_p1Ptr?.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_void_mut_ne_nullable_neg(void * _Nullable __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_void_mut_ne_nullable_neg(_ p: inout MutableRawSpan?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_mut_ne_nullable_neg(_pPtr?.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_void_const(const void * __sized_by_or_null(n) p, int n);
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_void_const(p.baseAddress, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_void_const_compound(const void * __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_const_compound(p.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_void_const_compound_half_shared(const void * __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_void_const_compound_half_shared(p1.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_void_const_neg(const void * __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_const_neg(p.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull(const void * _Nonnull __sized_by_or_null(n) p, int n);
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const_nonnull(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_void_const_nonnull(p.baseAddress!, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_compound(const void * _Nonnull __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_const_nonnull_compound(p.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_compound_half_shared(const void * _Nonnull __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:152{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const_nonnull_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_void_const_nonnull_compound_half_shared(p1.baseAddress!, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_nonnull_neg(const void * _Nonnull __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_const_nonnull_neg(p.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_void_const_nullable(const void * _Nullable __sized_by_or_null(n) p, int n);
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const_nullable(_ p: UnsafeRawBufferPointer?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: unsafe p?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_void_const_nullable(p?.baseAddress, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_void_const_nullable_compound(const void * _Nullable __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const_nullable_compound(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_const_nullable_compound(p?.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_void_const_nullable_compound_half_shared(const void * _Nullable __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:154{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const_nullable_compound_half_shared(_ p1: UnsafeRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = unsafe p1?.count, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_void_const_nullable_compound_half_shared(p1?.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_void_const_nullable_neg(const void * _Nullable __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_void_const_nullable_neg(_ p: UnsafeRawBufferPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_void_const_nullable_neg(p?.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_void_const_ne(const void * __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_void_const_ne(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_void_const_ne_compound(const void * __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_const_ne_compound(_pPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_void_const_ne_compound_half_shared(const void * __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:149{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_void_const_ne_compound_half_shared(_p1Ptr.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_void_const_ne_neg(const void * __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_const_ne_neg(_pPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull(const void * _Nonnull __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne_nonnull(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_void_const_ne_nonnull(_pPtr.baseAddress!, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_compound(const void * _Nonnull __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:126{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_const_ne_nonnull_compound(_pPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_compound_half_shared(const void * _Nonnull __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:166{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne_nonnull_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_void_const_ne_nonnull_compound_half_shared(_p1Ptr.baseAddress!, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_void_const_ne_nonnull_neg(const void * _Nonnull __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_const_ne_nonnull_neg(_pPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_void_const_ne_nullable(const void * _Nullable __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne_nullable(_ p: RawSpan?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p?.byteCount ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_void_const_ne_nullable(_pPtr?.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_void_const_ne_nullable_compound(const void * _Nullable __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:128{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne_nullable_compound(_ p: RawSpan?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_const_ne_nullable_compound(_pPtr?.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_void_const_ne_nullable_compound_half_shared(const void * _Nullable __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:168{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne_nullable_compound_half_shared(_ p1: RawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = p1?.byteCount, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_void_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1?.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_void_const_ne_nullable_compound_half_shared(_p1Ptr?.baseAddress, size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_void_const_ne_nullable_neg(const void * _Nullable __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_void_const_ne_nullable_neg(_ p: RawSpan?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_void_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_void_const_ne_nullable_neg(_pPtr?.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_byte_mut(unsigned char * __sized_by_or_null(n) p, int n);
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut(_ p: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_byte_mut(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_byte_mut_compound(unsigned char * __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_mut_compound(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_byte_mut_compound_half_shared(unsigned char * __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:136{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_byte_mut_compound_half_shared(p1.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_byte_mut_neg(unsigned char * __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_mut_neg(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_mut_nonnull(unsigned char * _Nonnull __sized_by_or_null(n) p, int n);
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut_nonnull(_ p: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_byte_mut_nonnull(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_mut_nonnull_compound(unsigned char * _Nonnull __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut_nonnull_compound(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_mut_nonnull_compound(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_mut_nonnull_compound_half_shared(unsigned char * _Nonnull __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:153{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut_nonnull_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_byte_mut_nonnull_compound_half_shared(p1.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_mut_nonnull_neg(unsigned char * _Nonnull __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut_nonnull_neg(_ p: UnsafeMutableRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_mut_nonnull_neg(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_byte_mut_nullable(unsigned char * _Nullable __sized_by_or_null(n) p, int n);
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut_nullable(_ p: UnsafeMutableRawBufferPointer?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: unsafe p?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_byte_mut_nullable(p?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_byte_mut_nullable_compound(unsigned char * _Nullable __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut_nullable_compound(_ p: UnsafeMutableRawBufferPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_mut_nullable_compound(p?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_byte_mut_nullable_compound_half_shared(unsigned char * _Nullable __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:155{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut_nullable_compound_half_shared(_ p1: UnsafeMutableRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = unsafe p1?.count, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_byte_mut_nullable_compound_half_shared(p1?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_byte_mut_nullable_neg(unsigned char * _Nullable __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_mut_nullable_neg(_ p: UnsafeMutableRawBufferPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_mut_nullable_neg(p?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_byte_mut_ne(unsigned char * __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_byte_mut_ne(_ p: inout MutableRawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_byte_mut_ne(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_byte_mut_ne_compound(unsigned char * __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_byte_mut_ne_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_mut_ne_compound(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_byte_mut_ne_compound_half_shared(unsigned char * __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:150{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sbon_byte_mut_ne_compound_half_shared(_ p1: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_byte_mut_ne_compound_half_shared(_p1Ptr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_byte_mut_ne_neg(unsigned char * __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_byte_mut_ne_neg(_ p: inout MutableRawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_mut_ne_neg(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_mut_ne_nonnull(unsigned char * _Nonnull __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_byte_mut_ne_nonnull(_ p: inout MutableRawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_byte_mut_ne_nonnull(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_mut_ne_nonnull_compound(unsigned char * _Nonnull __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:127{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_byte_mut_ne_nonnull_compound(_ p: inout MutableRawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_mut_ne_nonnull_compound(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_mut_ne_nonnull_compound_half_shared(unsigned char * _Nonnull __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:167{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sbon_byte_mut_ne_nonnull_compound_half_shared(_ p1: inout MutableRawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_byte_mut_ne_nonnull_compound_half_shared(_p1Ptr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_mut_ne_nonnull_neg(unsigned char * _Nonnull __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_byte_mut_ne_nonnull_neg(_ p: inout MutableRawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_mut_ne_nonnull_neg(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_byte_mut_ne_nullable(unsigned char * _Nullable __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_byte_mut_ne_nullable(_ p: inout MutableRawSpan?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p?.byteCount ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p?.withUnsafeMutableBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_byte_mut_ne_nullable(_pPtr?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_byte_mut_ne_nullable_compound(unsigned char * _Nullable __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:129{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_byte_mut_ne_nullable_compound(_ p: inout MutableRawSpan?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_mut_ne_nullable_compound(_pPtr?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_byte_mut_ne_nullable_compound_half_shared(unsigned char * _Nullable __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:169{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p1: copy p1) @_disfavoredOverload public func sbon_byte_mut_ne_nullable_compound_half_shared(_ p1: inout MutableRawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = p1?.byteCount, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1?.withUnsafeMutableBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_byte_mut_ne_nullable_compound_half_shared(_p1Ptr?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_byte_mut_ne_nullable_neg(unsigned char * _Nullable __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sbon_byte_mut_ne_nullable_neg(_ p: inout MutableRawSpan?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeMutableBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_mut_ne_nullable_neg(_pPtr?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_byte_const(const unsigned char * __sized_by_or_null(n) p, int n);
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_byte_const(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_byte_const_compound(const unsigned char * __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_const_compound(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_byte_const_compound_half_shared(const unsigned char * __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_byte_const_compound_half_shared(p1.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_byte_const_neg(const unsigned char * __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_const_neg(p.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_const_nonnull(const unsigned char * _Nonnull __sized_by_or_null(n) p, int n);
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const_nonnull(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_byte_const_nonnull(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_const_nonnull_compound(const unsigned char * _Nonnull __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_const_nonnull_compound(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_const_nonnull_compound_half_shared(const unsigned char * _Nonnull __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:161{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const_nonnull_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_byte_const_nonnull_compound_half_shared(p1.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_const_nonnull_neg(const unsigned char * _Nonnull __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_const_nonnull_neg(p.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_byte_const_nullable(const unsigned char * _Nullable __sized_by_or_null(n) p, int n);
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const_nullable(_ p: UnsafeRawBufferPointer?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: unsafe p?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_byte_const_nullable(p?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_byte_const_nullable_compound(const unsigned char * _Nullable __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const_nullable_compound(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_const_nullable_compound(p?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_byte_const_nullable_compound_half_shared(const unsigned char * _Nullable __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:163{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const_nullable_compound_half_shared(_ p1: UnsafeRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = unsafe p1?.count, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_byte_const_nullable_compound_half_shared(p1?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_byte_const_nullable_neg(const unsigned char * _Nullable __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_byte_const_nullable_neg(_ p: UnsafeRawBufferPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_byte_const_nullable_neg(p?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_byte_const_ne(const unsigned char * __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_byte_const_ne(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_byte_const_ne_compound(const unsigned char * __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_const_ne_compound(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_byte_const_ne_compound_half_shared(const unsigned char * __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:158{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_byte_const_ne_compound_half_shared(_p1Ptr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_byte_const_ne_neg(const unsigned char * __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_const_ne_neg(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_const_ne_nonnull(const unsigned char * _Nonnull __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne_nonnull(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_byte_const_ne_nonnull(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_const_ne_nonnull_compound(const unsigned char * _Nonnull __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_const_ne_nonnull_compound(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_const_ne_nonnull_compound_half_shared(const unsigned char * _Nonnull __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:175{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne_nonnull_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_byte_const_ne_nonnull_compound_half_shared(_p1Ptr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_byte_const_ne_nonnull_neg(const unsigned char * _Nonnull __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_const_ne_nonnull_neg(_pPtr.baseAddress!.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_byte_const_ne_nullable(const unsigned char * _Nullable __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne_nullable(_ p: RawSpan?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p?.byteCount ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_byte_const_ne_nullable(_pPtr?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_byte_const_ne_nullable_compound(const unsigned char * _Nullable __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne_nullable_compound(_ p: RawSpan?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_const_ne_nullable_compound(_pPtr?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_byte_const_ne_nullable_compound_half_shared(const unsigned char * _Nullable __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:177{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne_nullable_compound_half_shared(_ p1: RawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = p1?.byteCount, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_byte_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1?.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_byte_const_ne_nullable_compound_half_shared(_p1Ptr?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_byte_const_ne_nullable_neg(const unsigned char * _Nullable __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_byte_const_ne_nullable_neg(_ p: RawSpan?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_byte_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_byte_const_ne_nullable_neg(_pPtr?.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_char_const_ne_nullable(const char * _Nullable __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_char_const_ne_nullable(_ p: RawSpan?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p?.byteCount ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_char_const_ne_nullable(_pPtr?.baseAddress?.assumingMemoryBound(to: CChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_opaque_mut(struct fwd_t * __sized_by_or_null(n) p, int n);
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_opaque_mut(OpaquePointer(p.baseAddress), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_opaque_mut_compound(struct fwd_t * __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_mut_compound(OpaquePointer(p.baseAddress), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_opaque_mut_compound_half_shared(struct fwd_t * __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_mut_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_opaque_mut_compound_half_shared(OpaquePointer(p1.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_opaque_mut_neg(struct fwd_t * __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_mut_neg(OpaquePointer(p.baseAddress), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_mut_nonnull(struct fwd_t * _Nonnull __sized_by_or_null(n) p, int n);
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut_nonnull(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_opaque_mut_nonnull(OpaquePointer(p.baseAddress!), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_mut_nonnull_compound(struct fwd_t * _Nonnull __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_mut_nonnull_compound(OpaquePointer(p.baseAddress!), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_mut_nonnull_compound_half_shared(struct fwd_t * _Nonnull __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:154{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut_nonnull_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_mut_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_opaque_mut_nonnull_compound_half_shared(OpaquePointer(p1.baseAddress!), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_mut_nonnull_neg(struct fwd_t * _Nonnull __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_mut_nonnull_neg(OpaquePointer(p.baseAddress!), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_opaque_mut_nullable(struct fwd_t * _Nullable __sized_by_or_null(n) p, int n);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut_nullable(_ p: UnsafeRawBufferPointer?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: unsafe p?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_opaque_mut_nullable(OpaquePointer(p?.baseAddress), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_opaque_mut_nullable_compound(struct fwd_t * _Nullable __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut_nullable_compound(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_mut_nullable_compound(OpaquePointer(p?.baseAddress), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_opaque_mut_nullable_compound_half_shared(struct fwd_t * _Nullable __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:156{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut_nullable_compound_half_shared(_ p1: UnsafeRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = unsafe p1?.count, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_mut_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_opaque_mut_nullable_compound_half_shared(OpaquePointer(p1?.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_opaque_mut_nullable_neg(struct fwd_t * _Nullable __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_mut_nullable_neg(_ p: UnsafeRawBufferPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_mut_nullable_neg(OpaquePointer(p?.baseAddress), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_opaque_mut_ne(struct fwd_t * __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_opaque_mut_ne(OpaquePointer(_pPtr.baseAddress), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_opaque_mut_ne_compound(struct fwd_t * __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_mut_ne_compound(OpaquePointer(_pPtr.baseAddress), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_opaque_mut_ne_compound_half_shared(struct fwd_t * __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:151{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_mut_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_opaque_mut_ne_compound_half_shared(OpaquePointer(_p1Ptr.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_opaque_mut_ne_neg(struct fwd_t * __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_mut_ne_neg(OpaquePointer(_pPtr.baseAddress), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_mut_ne_nonnull(struct fwd_t * _Nonnull __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne_nonnull(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_opaque_mut_ne_nonnull(OpaquePointer(_pPtr.baseAddress!), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_mut_ne_nonnull_compound(struct fwd_t * _Nonnull __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:128{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_mut_ne_nonnull_compound(OpaquePointer(_pPtr.baseAddress!), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_mut_ne_nonnull_compound_half_shared(struct fwd_t * _Nonnull __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:168{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne_nonnull_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_mut_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_opaque_mut_ne_nonnull_compound_half_shared(OpaquePointer(_p1Ptr.baseAddress!), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_mut_ne_nonnull_neg(struct fwd_t * _Nonnull __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_mut_ne_nonnull_neg(OpaquePointer(_pPtr.baseAddress!), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_opaque_mut_ne_nullable(struct fwd_t * _Nullable __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne_nullable(_ p: RawSpan?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p?.byteCount ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_opaque_mut_ne_nullable(OpaquePointer(_pPtr?.baseAddress), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_opaque_mut_ne_nullable_compound(struct fwd_t * _Nullable __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:130{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne_nullable_compound(_ p: RawSpan?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_mut_ne_nullable_compound(OpaquePointer(_pPtr?.baseAddress), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_opaque_mut_ne_nullable_compound_half_shared(struct fwd_t * _Nullable __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:170{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne_nullable_compound_half_shared(_ p1: RawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = p1?.byteCount, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_mut_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1?.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_opaque_mut_ne_nullable_compound_half_shared(OpaquePointer(_p1Ptr?.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_opaque_mut_ne_nullable_neg(struct fwd_t * _Nullable __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_mut_ne_nullable_neg(_ p: RawSpan?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_mut_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_mut_ne_nullable_neg(OpaquePointer(_pPtr?.baseAddress), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_opaque_const(const struct fwd_t * __sized_by_or_null(n) p, int n);
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_opaque_const(OpaquePointer(p.baseAddress), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_opaque_const_compound(const struct fwd_t * __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_const_compound(OpaquePointer(p.baseAddress), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_opaque_const_compound_half_shared(const struct fwd_t * __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_opaque_const_compound_half_shared(OpaquePointer(p1.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_opaque_const_neg(const struct fwd_t * __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_const_neg(OpaquePointer(p.baseAddress), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_const_nonnull(const struct fwd_t * _Nonnull __sized_by_or_null(n) p, int n);
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const_nonnull(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_opaque_const_nonnull(OpaquePointer(p.baseAddress!), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_const_nonnull_compound(const struct fwd_t * _Nonnull __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:122{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const_nonnull_compound(_ p: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_const_nonnull_compound(OpaquePointer(p.baseAddress!), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_const_nonnull_compound_half_shared(const struct fwd_t * _Nonnull __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:162{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const_nonnull_compound_half_shared(_ p1: UnsafeRawBufferPointer, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_opaque_const_nonnull_compound_half_shared(OpaquePointer(p1.baseAddress!), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_const_nonnull_neg(const struct fwd_t * _Nonnull __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const_nonnull_neg(_ p: UnsafeRawBufferPointer, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_const_nonnull_neg(OpaquePointer(p.baseAddress!), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_opaque_const_nullable(const struct fwd_t * _Nullable __sized_by_or_null(n) p, int n);
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const_nullable(_ p: UnsafeRawBufferPointer?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: unsafe p?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe sbon_opaque_const_nullable(OpaquePointer(p?.baseAddress), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sbon_opaque_const_nullable_compound(const struct fwd_t * _Nullable __sized_by_or_null(size * len) p, int size, int len);
// expected-expansion@-1:124{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const_nullable_compound(_ p: UnsafeRawBufferPointer?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_const_nullable_compound(OpaquePointer(p?.baseAddress), size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_opaque_const_nullable_compound_half_shared(const struct fwd_t * _Nullable __sized_by_or_null(size * len) p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:164{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const_nullable_compound_half_shared(_ p1: UnsafeRawBufferPointer?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = unsafe p1?.count, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe sbon_opaque_const_nullable_compound_half_shared(OpaquePointer(p1?.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void sbon_opaque_const_nullable_neg(const struct fwd_t * _Nullable __sized_by_or_null(-size) p, int size);
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sbon_opaque_const_nullable_neg(_ p: UnsafeRawBufferPointer?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = unsafe p?.count, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sbon_opaque_const_nullable_neg(OpaquePointer(p?.baseAddress), size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sbon_opaque_const_ne(const struct fwd_t * __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_opaque_const_ne(OpaquePointer(_pPtr.baseAddress), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_opaque_const_ne_compound(const struct fwd_t * __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_const_ne_compound(OpaquePointer(_pPtr.baseAddress), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_opaque_const_ne_compound_half_shared(const struct fwd_t * __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:159{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_opaque_const_ne_compound_half_shared(OpaquePointer(_p1Ptr.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_opaque_const_ne_neg(const struct fwd_t * __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_const_ne_neg(OpaquePointer(_pPtr.baseAddress), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_const_ne_nonnull(const struct fwd_t * _Nonnull __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne_nonnull(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_opaque_const_ne_nonnull(OpaquePointer(_pPtr.baseAddress!), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_const_ne_nonnull_compound(const struct fwd_t * _Nonnull __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:136{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne_nonnull_compound(_ p: RawSpan, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_const_ne_nonnull_compound(OpaquePointer(_pPtr.baseAddress!), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_const_ne_nonnull_compound_half_shared(const struct fwd_t * _Nonnull __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:176{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne_nonnull_compound_half_shared(_ p1: RawSpan, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if p1.byteCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), p1.byteCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_opaque_const_ne_nonnull_compound_half_shared(OpaquePointer(_p1Ptr.baseAddress!), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__sized_by_or_null' and '_Nonnull'; did you mean '__sized_by' instead?}}
void sbon_opaque_const_ne_nonnull_neg(const struct fwd_t * _Nonnull __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:117{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne_nonnull_neg(_ p: RawSpan, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.byteCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, p.byteCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_const_ne_nonnull_neg(OpaquePointer(_pPtr.baseAddress!), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_opaque_const_ne_nullable(const struct fwd_t * _Nullable __sized_by_or_null(n) __noescape p, int n);
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne_nullable(_ p: RawSpan?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p?.byteCount ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sbon_opaque_const_ne_nullable(OpaquePointer(_pPtr?.baseAddress), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sbon_opaque_const_ne_nullable_compound(const struct fwd_t * _Nullable __sized_by_or_null(size * len) __noescape p, int size, int len);
// expected-expansion@-1:138{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne_nullable_compound(_ p: RawSpan?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_const_ne_nullable_compound(OpaquePointer(_pPtr?.baseAddress), size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void sbon_opaque_const_ne_nullable_compound_half_shared(const struct fwd_t * _Nullable __sized_by_or_null(size * len) __noescape p1, int size, int len, int *__counted_by(len) p2);
// expected-expansion@-1:178{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne_nullable_compound_half_shared(_ p1: RawSpan?, _ size: CInt, _ p2: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: p2.count)!|}}
//   expected-remark@4{{macro content: |    if let _p1Count = p1?.byteCount, _p1Count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("sbon_opaque_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _p1Count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _p1Ptr = p1?.withUnsafeBytes {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(p1)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe sbon_opaque_const_ne_nullable_compound_half_shared(OpaquePointer(_p1Ptr?.baseAddress), size, len, p2.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void sbon_opaque_const_ne_nullable_neg(const struct fwd_t * _Nullable __sized_by_or_null(-size) __noescape p, int size);
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sbon_opaque_const_ne_nullable_neg(_ p: RawSpan?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _pCount = p?.byteCount, _pCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sbon_opaque_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _pCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _pPtr = p?.withUnsafeBytes {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe sbon_opaque_const_ne_nullable_neg(OpaquePointer(_pPtr?.baseAddress), size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}
