// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

//--- test.swift

// -----------------------------------------------------------------------
// UnsafeBufferPointer variants (no __noescape on the C declaration)
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_const(_ x: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull(_ x: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable(_ x: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Span variants (__noescape on the C declaration)
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_const_ne(_ x: Span<CInt>) {}
// expected-expansion@-1:48{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull(_ x: Span<CInt>) {}
// expected-expansion@-1:56{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable(_ x: Span<CInt>) {}
// expected-expansion@-1:57{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// UnsafeBufferPointer + __counted_by_or_null
// -----------------------------------------------------------------------
@c @implementation
public func cbon_int_const(_ x: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable(_ x: UnsafeBufferPointer<CInt>?) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull(_ x: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Span + __counted_by_or_null + __noescape
// -----------------------------------------------------------------------
@c @implementation
public func cbon_int_const_ne(_ x: Span<CInt>) {}
// expected-expansion@-1:50{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable(_ x: Span<CInt>?) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable(_ x: UnsafePointer<CInt>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull(_ x: Span<CInt>) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// "Safe" implementations that require `unsafe` when called
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_const_ne_nonnull_result_nonnull(_ x: Span<CInt>) -> UnsafePointer<CChar> {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_result_nonnull(_ x: UnsafePointer<CInt>, _ len: CInt) -> UnsafePointer<CChar> {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    return unsafe cb_int_const_ne_nonnull_result_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_result_nullable(_ x: Span<CInt>) -> UnsafePointer<CChar>? {
  fatalError()
}
// expected-expansion@-1:2{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_result_nullable(_ x: UnsafePointer<CInt>, _ len: CInt) -> UnsafePointer<CChar>? {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    return unsafe cb_int_const_ne_nonnull_result_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@unsafe @c @implementation
public func cb_int_const_ne_nonnull_explicit_unsafe(_ x: Span<CInt>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_explicit_unsafe(_ x: UnsafePointer<CInt>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_ne_nonnull_explicit_unsafe(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

// -----------------------------------------------------------------------
// Every other combination of attribute, pointee, __noescape, nullability
// and count shape.
// -----------------------------------------------------------------------
@c @implementation
public func cb_int_const_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_compound(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:139{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_compound_half_shared(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nonnull_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nonnull_neg(_ x: UnsafePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_int_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_nullable_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_nullable_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_int_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_compound(_ x: Span<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_compound_half_shared(_ x: Span<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_neg(_ x: Span<CInt>, _ size: CInt) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_compound(_ x: Span<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_compound(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_compound_half_shared(_ x: Span<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:127{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_int_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nonnull_neg(_ x: Span<CInt>, _ size: CInt) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nonnull_neg(_ x: UnsafePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_int_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_compound(_ x: Span<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_compound_half_shared(_ x: Span<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:128{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_int_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_int_const_ne_nullable_neg(_ x: Span<CInt>, _ size: CInt) {}
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_int_const_ne_nullable_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@7{{macro content: |    cb_int_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

// A one-byte pointee maps to a typed buffer or span, unlike with `__sized_by`.
@c @implementation
public func cb_byte_const(_ x: UnsafeBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nonnull(_ x: UnsafeBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nonnull(_ x: UnsafePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nonnull_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nonnull_compound(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:149{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nonnull_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_byte_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nonnull_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nonnull_neg(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_byte_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nullable(_ x: UnsafeBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nullable(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nullable_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nullable_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:150{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nullable_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_nullable_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_nullable_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_byte_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne(_ x: Span<CUnsignedChar>) {}
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_compound(_ x: Span<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_compound_half_shared(_ x: Span<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:129{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_neg(_ x: Span<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nonnull(_ x: Span<CUnsignedChar>) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nonnull(_ x: UnsafePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nonnull_compound(_ x: Span<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nonnull_compound(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nonnull_compound_half_shared(_ x: Span<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_byte_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nonnull_neg(_ x: Span<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nonnull_neg(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_byte_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nullable(_ x: Span<CUnsignedChar>) {}
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nullable(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nullable_compound(_ x: Span<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nullable_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nullable_compound_half_shared(_ x: Span<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:138{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_byte_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_byte_const_ne_nullable_neg(_ x: Span<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_byte_const_ne_nullable_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@7{{macro content: |    cb_byte_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const(_ x: UnsafeBufferPointer<point>) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nonnull(_ x: UnsafeBufferPointer<point>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nonnull(_ x: UnsafePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nonnull_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nonnull_compound(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nonnull_compound_half_shared(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_struct_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nonnull_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nonnull_neg(_ x: UnsafePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cb_struct_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nullable(_ x: UnsafeBufferPointer<point>) {}
// expected-expansion@-1:73{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nullable(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nullable_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nullable_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:144{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nullable_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_nullable_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_nullable_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@7{{macro content: |    unsafe cb_struct_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne(_ x: Span<point>) {}
// expected-expansion@-1:52{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_compound(_ x: Span<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_compound_half_shared(_ x: Span<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_neg(_ x: Span<point>, _ size: CInt) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nonnull(_ x: Span<point>) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nonnull(_ x: UnsafePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nonnull_compound(_ x: Span<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nonnull_compound(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nonnull_compound_half_shared(_ x: Span<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cb_struct_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nonnull_neg(_ x: Span<point>, _ size: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nonnull_neg(_ x: UnsafePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cb_struct_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nullable(_ x: Span<point>) {}
// expected-expansion@-1:61{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nullable(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne_nullable(_safeArg0)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nullable_compound(_ x: Span<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nullable_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nullable_compound_half_shared(_ x: Span<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:132{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@7{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@8{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@9{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@10{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@11{{macro content: |    unsafe cb_struct_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

@c @implementation
public func cb_struct_const_ne_nullable_neg(_ x: Span<point>, _ size: CInt) {}
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cb_struct_const_ne_nullable_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    precondition(unsafe x != nil || _count0 == 0, "null buffer with non-zero count")|}}
//   expected-remark@6{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@7{{macro content: |    cb_struct_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@8{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_compound(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_compound_half_shared(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nonnull_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nonnull_neg(_ x: UnsafePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_compound(_ x: UnsafeBufferPointer<CInt>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CInt>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_nullable_neg(_ x: UnsafeBufferPointer<CInt>?, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_nullable_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_int_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_compound(_ x: Span<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_compound_half_shared(_ x: Span<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_neg(_ x: Span<CInt>, _ size: CInt) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CInt>() }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_compound(_ x: Span<CInt>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_compound(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_compound_half_shared(_ x: Span<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:129{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<CInt>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nonnull_neg(_ x: Span<CInt>, _ size: CInt) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nonnull_neg(_ x: UnsafePointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_compound(_ x: Span<CInt>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_compound(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_compound_half_shared(_ x: Span<CInt>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<CInt>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_int_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_int_const_ne_nullable_neg(_ x: Span<CInt>?, _ size: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_int_const_ne_nullable_neg(_ x: UnsafePointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CInt>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_int_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const(_ x: UnsafeBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nonnull(_ x: UnsafeBufferPointer<CUnsignedChar>) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nonnull(_ x: UnsafePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nonnull_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nonnull_compound(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:151{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nonnull_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nonnull_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nonnull_neg(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nullable(_ x: UnsafeBufferPointer<CUnsignedChar>?) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nullable(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nullable_compound(_ x: UnsafeBufferPointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nullable_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:153{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nullable_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_nullable_neg(_ x: UnsafeBufferPointer<CUnsignedChar>?, _ size: CInt) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_nullable_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_byte_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne(_ x: Span<CUnsignedChar>) {}
// expected-expansion@-1:60{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_compound(_ x: Span<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_compound_half_shared(_ x: Span<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_neg(_ x: Span<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<CUnsignedChar>() }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nonnull(_ x: Span<CUnsignedChar>) {}
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nonnull(_ x: UnsafePointer<CUnsignedChar>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nonnull_compound(_ x: Span<CUnsignedChar>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nonnull_compound(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nonnull_compound_half_shared(_ x: Span<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:139{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nonnull_neg(_ x: Span<CUnsignedChar>, _ size: CInt) {}
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nonnull_neg(_ x: UnsafePointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nullable(_ x: Span<CUnsignedChar>?) {}
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nullable(_ x: UnsafePointer<CUnsignedChar>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CUnsignedChar>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nullable_compound(_ x: Span<CUnsignedChar>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nullable_compound(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CUnsignedChar>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nullable_compound_half_shared(_ x: Span<CUnsignedChar>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CUnsignedChar>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_byte_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_byte_const_ne_nullable_neg(_ x: Span<CUnsignedChar>?, _ size: CInt) {}
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_byte_const_ne_nullable_neg(_ x: UnsafePointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<CUnsignedChar>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_byte_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const(_ x: UnsafeBufferPointer<point>) {}
// expected-expansion@-1:66{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nonnull(_ x: UnsafeBufferPointer<point>) {}
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nonnull(_ x: UnsafePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nonnull_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nonnull_compound(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nonnull_compound_half_shared(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nonnull_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {}
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nonnull_neg(_ x: UnsafePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nullable(_ x: UnsafeBufferPointer<point>?) {}
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nullable(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nullable_compound(_ x: UnsafeBufferPointer<point>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nullable_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<point>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:147{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nullable_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_nullable_neg(_ x: UnsafeBufferPointer<point>?, _ size: CInt) {}
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_nullable_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe x.map { unsafe UnsafeBufferPointer(start: $0, count: _count0) }|}}
//   expected-remark@6{{macro content: |    unsafe cbon_struct_const_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne(_ x: Span<point>) {}
// expected-expansion@-1:54{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_compound(_ x: Span<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_compound_half_shared(_ x: Span<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:125{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_ne_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_neg(_ x: Span<point>, _ size: CInt) {}
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { Span<point>() }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nonnull(_ x: Span<point>) {}
// expected-expansion@-1:62{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nonnull(_ x: UnsafePointer<point>, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(len)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nonnull(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nonnull_compound(_ x: Span<point>, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nonnull_compound(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nonnull_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nonnull_compound_half_shared(_ x: Span<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nonnull_compound_half_shared(_ x: UnsafePointer<point>, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int((size * len))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_ne_nonnull_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nonnull_neg(_ x: Span<point>, _ size: CInt) {}
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nonnull_neg(_ x: UnsafePointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(-size)|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe Span(_unsafeStart: x, count: _count0)|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nonnull_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nullable(_ x: Span<point>?) {}
// expected-expansion@-1:64{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nullable(_ x: UnsafePointer<point>?, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(len) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<point>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nullable(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nullable_compound(_ x: Span<point>?, _ size: CInt, _ len: CInt) {}
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nullable_compound(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<point>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nullable_compound(_safeArg0, size, len)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nullable_compound_half_shared(_ x: Span<point>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {}
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nullable_compound_half_shared(_ x: UnsafePointer<point>?, _ size: CInt, _ len: CInt, _ y: UnsafeMutableRawPointer?) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int((size * len)) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<point>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    let _count1 = Int(len)|}}
//   expected-remark@7{{macro content: |    precondition(_count1 >= 0, "buffer with negative count")|}}
//   expected-remark@8{{macro content: |    precondition(unsafe y != nil || _count1 == 0, "null buffer with non-zero count")|}}
//   expected-remark@9{{macro content: |    let _safeArg1 = unsafe UnsafeMutableRawBufferPointer(start: y, count: _count1)|}}
//   expected-remark@10{{macro content: |    unsafe cbon_struct_const_ne_nullable_compound_half_shared(_safeArg0, size, _safeArg1)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

@c @implementation
public func cbon_struct_const_ne_nullable_neg(_ x: Span<point>?, _ size: CInt) {}
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func cbon_struct_const_ne_nullable_neg(_ x: UnsafePointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    let _count0 = (unsafe x != nil) ? Int(-size) : 0|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "non-null buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0: Span<point>? = if unsafe x != nil { unsafe Span(_unsafeStart: x!, count: _count0) } else { nil }|}}
//   expected-remark@6{{macro content: |    cbon_struct_const_ne_nullable_neg(_safeArg0, size)|}}
//   expected-remark@7{{macro content: |}|}}
// }}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
// expected-note@+1 24{{expanded from macro '__counted_by_or_null'}}
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))
#define __noescape __attribute__((noescape))
#define __sized_by(x) __attribute__((__sized_by__(x)))

// UnsafeBufferPointer variants (__counted_by without __noescape):
void cb_int_const(const int *__counted_by(len) x, int len);
// expected-expansion@-1:58{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const(_ x: UnsafeBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_int_const(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}
void cb_int_const_nonnull(const int * _Nonnull __counted_by(len) x, int len);
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_nonnull(_ x: UnsafeBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_int_const_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}
void cb_int_const_nullable(const int * _Nullable __counted_by(len) x, int len);
// expected-expansion@-1:78{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_nullable(_ x: UnsafeBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_int_const_nullable(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// Span variants (__counted_by with __noescape):
void cb_int_const_ne(const int *__counted_by(len) __noescape x, int len);
// expected-expansion@-1:72{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne(_ x: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}
void cb_int_const_ne_nonnull(const int * _Nonnull __counted_by(len) __noescape x, int len);
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nonnull(_ x: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}
void cb_int_const_ne_nullable(const int * _Nullable __counted_by(len) __noescape x, int len);
// expected-expansion@-1:92{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nullable(_ x: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_nullable(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// UnsafeBufferPointer variants (__counted_by_or_null without __noescape):
void cbon_int_const(const int *__counted_by_or_null(len) x, int len);
// expected-expansion@-1:68{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const(_ x: UnsafeBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_int_const(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}
void cbon_int_const_nullable(const int * _Nullable __counted_by_or_null(len) x, int len);
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_nullable(_ x: UnsafeBufferPointer<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: unsafe x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_int_const_nullable(x?.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull(const int * _Nonnull __counted_by_or_null(len) x, int len);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_nonnull(_ x: UnsafeBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_int_const_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// Span variants (__counted_by_or_null with __noescape):
void cbon_int_const_ne(const int *__counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:82{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne(_ x: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_int_const_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}
void cbon_int_const_ne_nullable(const int * _Nullable __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_nullable(_ x: Span<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_int_const_ne_nullable(_xPtr?.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}
// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull(const int * _Nonnull __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_nonnull(_ x: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_int_const_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

const char * _Nonnull cb_int_const_ne_nonnull_result_nonnull(const int * _Nonnull __counted_by(len) __noescape x, int len);
// expected-expansion@-1:122{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nonnull_result_nonnull(_ x: Span<CInt>) -> UnsafePointer<CChar> {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_nonnull_result_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}
const char * _Nullable cb_int_const_ne_nonnull_result_nullable(const int * _Nonnull __counted_by(len) __noescape x, int len);
// expected-expansion@-1:124{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nonnull_result_nullable(_ x: Span<CInt>) -> UnsafePointer<CChar>? {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_nonnull_result_nullable(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// A function that is explicitly `@unsafe` in Swift must be called with `unsafe`
// even though its only argument is a `Span`.
void cb_int_const_ne_nonnull_explicit_unsafe(const int * _Nonnull __counted_by(len) __noescape x, int len);
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nonnull_explicit_unsafe(_ x: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_nonnull_explicit_unsafe(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// Every other combination of attribute, pointee, __noescape, nullability and
// count shape:
struct point { int x; int y; };

void cb_int_const_compound(const int *__counted_by(size * len) x, int size, int len);
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_const_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_const_compound_half_shared(const int *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_int_const_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_int_const_neg(const int *__counted_by(-size) x, int size);
// expected-expansion@-1:65{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_const_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_const_nonnull_compound(const int * _Nonnull __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_nonnull_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_const_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_const_nonnull_compound_half_shared(const int * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:139{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_int_const_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_int_const_nonnull_neg(const int * _Nonnull __counted_by(-size) x, int size);
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_nonnull_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_const_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_const_nullable_compound(const int * _Nullable __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_nullable_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_const_nullable_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_const_nullable_compound_half_shared(const int * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:141{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_int_const_nullable_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_int_const_nullable_neg(const int * _Nullable __counted_by(-size) x, int size);
// expected-expansion@-1:85{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_const_nullable_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_int_const_nullable_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_int_const_ne_compound(const int *__counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_compound(_ x: Span<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_const_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_int_const_ne_compound_half_shared(const int *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:135{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_compound_half_shared(_ x: Span<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_int_const_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_int_const_ne_neg(const int *__counted_by(-size) __noescape x, int size);
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_neg(_ x: Span<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_const_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_int_const_ne_nonnull_compound(const int * _Nonnull __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nonnull_compound(_ x: Span<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_const_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_int_const_ne_nonnull_compound_half_shared(const int * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:153{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nonnull_compound_half_shared(_ x: Span<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_int_const_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_int_const_ne_nonnull_neg(const int * _Nonnull __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nonnull_neg(_ x: Span<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_const_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_int_const_ne_nullable_compound(const int * _Nullable __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nullable_compound(_ x: Span<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_const_ne_nullable_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_int_const_ne_nullable_compound_half_shared(const int * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:155{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nullable_compound_half_shared(_ x: Span<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_int_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_int_const_ne_nullable_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_int_const_ne_nullable_neg(const int * _Nullable __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nullable_neg(_ x: Span<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_int_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_int_const_ne_nullable_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_const(const unsigned char *__counted_by(len) x, int len);
// expected-expansion@-1:69{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const(_ x: UnsafeBufferPointer<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_byte_const(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_byte_const_compound(const unsigned char *__counted_by(size * len) x, int size, int len);
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_const_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_const_compound_half_shared(const unsigned char *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:132{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_byte_const_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_byte_const_neg(const unsigned char *__counted_by(-size) x, int size);
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_const_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_const_nonnull(const unsigned char * _Nonnull __counted_by(len) x, int len);
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const_nonnull(_ x: UnsafeBufferPointer<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_byte_const_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_byte_const_nonnull_compound(const unsigned char * _Nonnull __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const_nonnull_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_const_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_const_nonnull_compound_half_shared(const unsigned char * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:150{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_byte_const_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_byte_const_nonnull_neg(const unsigned char * _Nonnull __counted_by(-size) x, int size);
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const_nonnull_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_const_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_const_nullable(const unsigned char * _Nullable __counted_by(len) x, int len);
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const_nullable(_ x: UnsafeBufferPointer<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_byte_const_nullable(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_byte_const_nullable_compound(const unsigned char * _Nullable __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:115{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const_nullable_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_const_nullable_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_const_nullable_compound_half_shared(const unsigned char * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:152{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_byte_const_nullable_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_byte_const_nullable_neg(const unsigned char * _Nullable __counted_by(-size) x, int size);
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_byte_const_nullable_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_byte_const_nullable_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_byte_const_ne(const unsigned char *__counted_by(len) __noescape x, int len);
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne(_ x: Span<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_byte_const_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_byte_const_ne_compound(const unsigned char *__counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne_compound(_ x: Span<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_const_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_const_ne_compound_half_shared(const unsigned char *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:146{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne_compound_half_shared(_ x: Span<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_byte_const_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_byte_const_ne_neg(const unsigned char *__counted_by(-size) __noescape x, int size);
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne_neg(_ x: Span<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_const_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_const_ne_nonnull(const unsigned char * _Nonnull __counted_by(len) __noescape x, int len);
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne_nonnull(_ x: Span<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_byte_const_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_byte_const_ne_nonnull_compound(const unsigned char * _Nonnull __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:127{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne_nonnull_compound(_ x: Span<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_const_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_const_ne_nonnull_compound_half_shared(const unsigned char * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:164{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne_nonnull_compound_half_shared(_ x: Span<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_byte_const_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_byte_const_ne_nonnull_neg(const unsigned char * _Nonnull __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne_nonnull_neg(_ x: Span<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_const_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_const_ne_nullable(const unsigned char * _Nullable __counted_by(len) __noescape x, int len);
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne_nullable(_ x: Span<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_byte_const_ne_nullable(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_byte_const_ne_nullable_compound(const unsigned char * _Nullable __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:129{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne_nullable_compound(_ x: Span<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_const_ne_nullable_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_byte_const_ne_nullable_compound_half_shared(const unsigned char * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:166{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne_nullable_compound_half_shared(_ x: Span<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_byte_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_byte_const_ne_nullable_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_byte_const_ne_nullable_neg(const unsigned char * _Nullable __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_byte_const_ne_nullable_neg(_ x: Span<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_byte_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_byte_const_ne_nullable_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_const(const struct point *__counted_by(len) x, int len);
// expected-expansion@-1:70{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const(_ x: UnsafeBufferPointer<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_struct_const(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_struct_const_compound(const struct point *__counted_by(size * len) x, int size, int len);
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_const_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_const_compound_half_shared(const struct point *__counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:133{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_struct_const_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_struct_const_neg(const struct point *__counted_by(-size) x, int size);
// expected-expansion@-1:77{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_const_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_const_nonnull(const struct point * _Nonnull __counted_by(len) x, int len);
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const_nonnull(_ x: UnsafeBufferPointer<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_struct_const_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_struct_const_nonnull_compound(const struct point * _Nonnull __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const_nonnull_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_const_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_const_nonnull_compound_half_shared(const struct point * _Nonnull __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:151{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_struct_const_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_struct_const_nonnull_neg(const struct point * _Nonnull __counted_by(-size) x, int size);
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const_nonnull_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_const_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_const_nullable(const struct point * _Nullable __counted_by(len) x, int len);
// expected-expansion@-1:90{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const_nullable(_ x: UnsafeBufferPointer<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_struct_const_nullable(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_struct_const_nullable_compound(const struct point * _Nullable __counted_by(size * len) x, int size, int len);
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const_nullable_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_const_nullable_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_const_nullable_compound_half_shared(const struct point * _Nullable __counted_by(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:153{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cb_struct_const_nullable_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cb_struct_const_nullable_neg(const struct point * _Nullable __counted_by(-size) x, int size);
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_struct_const_nullable_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cb_struct_const_nullable_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cb_struct_const_ne(const struct point *__counted_by(len) __noescape x, int len);
// expected-expansion@-1:84{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne(_ x: Span<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_struct_const_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_struct_const_ne_compound(const struct point *__counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne_compound(_ x: Span<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_const_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_const_ne_compound_half_shared(const struct point *__counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:147{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne_compound_half_shared(_ x: Span<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_struct_const_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_struct_const_ne_neg(const struct point *__counted_by(-size) __noescape x, int size);
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne_neg(_ x: Span<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_const_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_const_ne_nonnull(const struct point * _Nonnull __counted_by(len) __noescape x, int len);
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne_nonnull(_ x: Span<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_struct_const_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_struct_const_ne_nonnull_compound(const struct point * _Nonnull __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:128{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne_nonnull_compound(_ x: Span<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_const_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_const_ne_nonnull_compound_half_shared(const struct point * _Nonnull __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:165{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne_nonnull_compound_half_shared(_ x: Span<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_struct_const_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_struct_const_ne_nonnull_neg(const struct point * _Nonnull __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne_nonnull_neg(_ x: Span<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_const_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_const_ne_nullable(const struct point * _Nullable __counted_by(len) __noescape x, int len);
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne_nullable(_ x: Span<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_struct_const_ne_nullable(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_struct_const_ne_nullable_compound(const struct point * _Nullable __counted_by(size * len) __noescape x, int size, int len);
// expected-expansion@-1:130{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne_nullable_compound(_ x: Span<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_const_ne_nullable_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cb_struct_const_ne_nullable_compound_half_shared(const struct point * _Nullable __counted_by(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:167{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne_nullable_compound_half_shared(_ x: Span<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cb_struct_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cb_struct_const_ne_nullable_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cb_struct_const_ne_nullable_neg(const struct point * _Nullable __counted_by(-size) __noescape x, int size);
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_struct_const_ne_nullable_neg(_ x: Span<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cb_struct_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cb_struct_const_ne_nullable_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_int_const_compound(const int *__counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_const_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_int_const_compound_half_shared(const int *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:131{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_int_const_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_int_const_neg(const int *__counted_by_or_null(-size) x, int size);
// expected-expansion@-1:75{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_const_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_compound(const int * _Nonnull __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_nonnull_compound(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_const_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_compound_half_shared(const int * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:149{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_int_const_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_nonnull_neg(const int * _Nonnull __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_nonnull_neg(_ x: UnsafeBufferPointer<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_const_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_int_const_nullable_compound(const int * _Nullable __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_nullable_compound(_ x: UnsafeBufferPointer<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_const_nullable_compound(x?.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_int_const_nullable_compound_half_shared(const int * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:151{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CInt>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_int_const_nullable_compound_half_shared(x?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_int_const_nullable_neg(const int * _Nullable __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:95{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_nullable_neg(_ x: UnsafeBufferPointer<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_int_const_nullable_neg(x?.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_int_const_ne_compound(const int *__counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_compound(_ x: Span<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_const_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_int_const_ne_compound_half_shared(const int *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:145{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_compound_half_shared(_ x: Span<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_int_const_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_int_const_ne_neg(const int *__counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:89{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_neg(_ x: Span<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_const_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_compound(const int * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:126{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_nonnull_compound(_ x: Span<CInt>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_const_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_compound_half_shared(const int * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:163{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_nonnull_compound_half_shared(_ x: Span<CInt>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_int_const_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_neg(const int * _Nonnull __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_nonnull_neg(_ x: Span<CInt>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_const_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_int_const_ne_nullable_compound(const int * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:128{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_nullable_compound(_ x: Span<CInt>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_const_ne_nullable_compound(_xPtr?.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_int_const_ne_nullable_compound_half_shared(const int * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:165{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_nullable_compound_half_shared(_ x: Span<CInt>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_int_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_int_const_ne_nullable_compound_half_shared(_xPtr?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_int_const_ne_nullable_neg(const int * _Nullable __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_nullable_neg(_ x: Span<CInt>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_int_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_int_const_ne_nullable_neg(_xPtr?.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_byte_const(const unsigned char *__counted_by_or_null(len) x, int len);
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const(_ x: UnsafeBufferPointer<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_byte_const(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cbon_byte_const_compound(const unsigned char *__counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_const_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_byte_const_compound_half_shared(const unsigned char *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:142{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_byte_const_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_byte_const_neg(const unsigned char *__counted_by_or_null(-size) x, int size);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_const_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_nonnull(const unsigned char * _Nonnull __counted_by_or_null(len) x, int len);
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const_nonnull(_ x: UnsafeBufferPointer<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_byte_const_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_nonnull_compound(const unsigned char * _Nonnull __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:123{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const_nonnull_compound(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_const_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_nonnull_compound_half_shared(const unsigned char * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:160{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_byte_const_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_nonnull_neg(const unsigned char * _Nonnull __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:104{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const_nonnull_neg(_ x: UnsafeBufferPointer<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_const_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_byte_const_nullable(const unsigned char * _Nullable __counted_by_or_null(len) x, int len);
// expected-expansion@-1:99{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const_nullable(_ x: UnsafeBufferPointer<CUnsignedChar>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: unsafe x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_byte_const_nullable(x?.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cbon_byte_const_nullable_compound(const unsigned char * _Nullable __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:125{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const_nullable_compound(_ x: UnsafeBufferPointer<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_const_nullable_compound(x?.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_byte_const_nullable_compound_half_shared(const unsigned char * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:162{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<CUnsignedChar>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_byte_const_nullable_compound_half_shared(x?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_byte_const_nullable_neg(const unsigned char * _Nullable __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_byte_const_nullable_neg(_ x: UnsafeBufferPointer<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_byte_const_nullable_neg(x?.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_byte_const_ne(const unsigned char *__counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne(_ x: Span<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_byte_const_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cbon_byte_const_ne_compound(const unsigned char *__counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne_compound(_ x: Span<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_const_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_byte_const_ne_compound_half_shared(const unsigned char *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:156{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne_compound_half_shared(_ x: Span<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_byte_const_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_byte_const_ne_neg(const unsigned char *__counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne_neg(_ x: Span<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_const_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_ne_nonnull(const unsigned char * _Nonnull __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne_nonnull(_ x: Span<CUnsignedChar>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_byte_const_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_ne_nonnull_compound(const unsigned char * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:137{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne_nonnull_compound(_ x: Span<CUnsignedChar>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_const_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_ne_nonnull_compound_half_shared(const unsigned char * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:174{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne_nonnull_compound_half_shared(_ x: Span<CUnsignedChar>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_byte_const_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_byte_const_ne_nonnull_neg(const unsigned char * _Nonnull __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:118{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne_nonnull_neg(_ x: Span<CUnsignedChar>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_const_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_byte_const_ne_nullable(const unsigned char * _Nullable __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:113{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne_nullable(_ x: Span<CUnsignedChar>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_byte_const_ne_nullable(_xPtr?.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cbon_byte_const_ne_nullable_compound(const unsigned char * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:139{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne_nullable_compound(_ x: Span<CUnsignedChar>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_const_ne_nullable_compound(_xPtr?.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_byte_const_ne_nullable_compound_half_shared(const unsigned char * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:176{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne_nullable_compound_half_shared(_ x: Span<CUnsignedChar>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_byte_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_byte_const_ne_nullable_compound_half_shared(_xPtr?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_byte_const_ne_nullable_neg(const unsigned char * _Nullable __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_byte_const_ne_nullable_neg(_ x: Span<CUnsignedChar>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_byte_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_byte_const_ne_nullable_neg(_xPtr?.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_struct_const(const struct point *__counted_by_or_null(len) x, int len);
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const(_ x: UnsafeBufferPointer<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_struct_const(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cbon_struct_const_compound(const struct point *__counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:106{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_const_compound(x.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_struct_const_compound_half_shared(const struct point *__counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:143{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_const_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_struct_const_compound_half_shared(x.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_struct_const_neg(const struct point *__counted_by_or_null(-size) x, int size);
// expected-expansion@-1:87{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_const_neg(x.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_nonnull(const struct point * _Nonnull __counted_by_or_null(len) x, int len);
// expected-expansion@-1:98{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const_nonnull(_ x: UnsafeBufferPointer<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_struct_const_nonnull(x.baseAddress!, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_nonnull_compound(const struct point * _Nonnull __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:124{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const_nonnull_compound(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_const_nonnull_compound(x.baseAddress!, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_nonnull_compound_half_shared(const struct point * _Nonnull __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:161{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const_nonnull_compound_half_shared(_ x: UnsafeBufferPointer<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_const_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_struct_const_nonnull_compound_half_shared(x.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_nonnull_neg(const struct point * _Nonnull __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:105{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const_nonnull_neg(_ x: UnsafeBufferPointer<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_const_nonnull_neg(x.baseAddress!, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_struct_const_nullable(const struct point * _Nullable __counted_by_or_null(len) x, int len);
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const_nullable(_ x: UnsafeBufferPointer<point>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: unsafe x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_struct_const_nullable(x?.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cbon_struct_const_nullable_compound(const struct point * _Nullable __counted_by_or_null(size * len) x, int size, int len);
// expected-expansion@-1:126{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const_nullable_compound(_ x: UnsafeBufferPointer<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_const_nullable_compound(x?.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_struct_const_nullable_compound_half_shared(const struct point * _Nullable __counted_by_or_null(size * len) x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:163{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const_nullable_compound_half_shared(_ x: UnsafeBufferPointer<point>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = unsafe x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_const_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    return unsafe cbon_struct_const_nullable_compound_half_shared(x?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@14{{macro content: |}|}}
// }}

void cbon_struct_const_nullable_neg(const struct point * _Nullable __counted_by_or_null(-size) x, int size);
// expected-expansion@-1:107{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_struct_const_nullable_neg(_ x: UnsafeBufferPointer<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = unsafe x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe cbon_struct_const_nullable_neg(x?.baseAddress, size)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void cbon_struct_const_ne(const struct point *__counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:94{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne(_ x: Span<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_struct_const_ne(_xPtr.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cbon_struct_const_ne_compound(const struct point *__counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:120{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne_compound(_ x: Span<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_ne_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_const_ne_compound(_xPtr.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_struct_const_ne_compound_half_shared(const struct point *__counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:157{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne_compound_half_shared(_ x: Span<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_const_ne_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_struct_const_ne_compound_half_shared(_xPtr.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_struct_const_ne_neg(const struct point *__counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:101{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne_neg(_ x: Span<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_ne_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_const_ne_neg(_xPtr.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_ne_nonnull(const struct point * _Nonnull __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:112{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne_nonnull(_ x: Span<point>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_struct_const_ne_nonnull(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_ne_nonnull_compound(const struct point * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:138{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne_nonnull_compound(_ x: Span<point>, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_ne_nonnull_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_const_ne_nonnull_compound(_xPtr.baseAddress!, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_ne_nonnull_compound_half_shared(const struct point * _Nonnull __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:175{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne_nonnull_compound_half_shared(_ x: Span<point>, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if x.count != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_const_ne_nonnull_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), x.count)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_struct_const_ne_nonnull_compound_half_shared(_xPtr.baseAddress!, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_struct_const_ne_nonnull_neg(const struct point * _Nonnull __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:119{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne_nonnull_neg(_ x: Span<point>, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if x.count != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_ne_nonnull_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, x.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_const_ne_nonnull_neg(_xPtr.baseAddress!, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_struct_const_ne_nullable(const struct point * _Nullable __counted_by_or_null(len) __noescape x, int len);
// expected-expansion@-1:114{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne_nullable(_ x: Span<point>?) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_struct_const_ne_nullable(_xPtr?.baseAddress, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cbon_struct_const_ne_nullable_compound(const struct point * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len);
// expected-expansion@-1:140{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne_nullable_compound(_ x: Span<point>?, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_ne_nullable_compound", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_const_ne_nullable_compound(_xPtr?.baseAddress, size, len)|}}
//   expected-remark@19{{macro content: |}|}}
// }}

void cbon_struct_const_ne_nullable_compound_half_shared(const struct point * _Nullable __counted_by_or_null(size * len) __noescape x, int size, int len, void *__sized_by(len) y);
// expected-expansion@-1:177{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne_nullable_compound_half_shared(_ x: Span<point>?, _ size: CInt, _ y: UnsafeMutableRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: y.count)!|}}
//   expected-remark@4{{macro content: |    if let _xCount = x?.count, _xCount != (size * len) {|}}
//   expected-remark@5{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@7{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@8{{macro content: |        }|}}
//   expected-remark@9{{macro content: |        _fail("cbon_struct_const_ne_nullable_compound_half_shared", expected, actual)|}}
//   expected-remark@10{{macro content: |      }|}}
//   expected-remark@11{{macro content: |      _boundsCheckFailure((size * len), _xCount)|}}
//   expected-remark@12{{macro content: |    }|}}
//   expected-remark@13{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@14{{macro content: |        unsafe $0|}}
//   expected-remark@15{{macro content: |    }|}}
//   expected-remark@16{{macro content: |    defer {|}}
//   expected-remark@17{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@18{{macro content: |    }|}}
//   expected-remark@19{{macro content: |    return unsafe cbon_struct_const_ne_nullable_compound_half_shared(_xPtr?.baseAddress, size, len, y.baseAddress)|}}
//   expected-remark@20{{macro content: |}|}}
// }}

void cbon_struct_const_ne_nullable_neg(const struct point * _Nullable __counted_by_or_null(-size) __noescape x, int size);
// expected-expansion@-1:121{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_struct_const_ne_nullable_neg(_ x: Span<point>?, _ size: CInt) {|}}
//   expected-remark@3{{macro content: |    if let _xCount = x?.count, _xCount != -size {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("cbon_struct_const_ne_nullable_neg", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(-size, _xCount)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    let _xPtr = x?.withUnsafeBufferPointer {|}}
//   expected-remark@13{{macro content: |        unsafe $0|}}
//   expected-remark@14{{macro content: |    }|}}
//   expected-remark@15{{macro content: |    defer {|}}
//   expected-remark@16{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@17{{macro content: |    }|}}
//   expected-remark@18{{macro content: |    return unsafe cbon_struct_const_ne_nullable_neg(_xPtr?.baseAddress, size)|}}
//   expected-remark@19{{macro content: |}|}}
// }}
