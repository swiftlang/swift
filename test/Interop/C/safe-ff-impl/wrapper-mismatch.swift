// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

//--- test.swift
@c @implementation
// expected-error@+3{{'@implementation' global function 'mismatch' has result type 'Bool', but the matching C declaration requires 'CInt' (aka 'Int32')}} {{children:
//   expected-note@#mismatch{{'mismatch' can be implemented in Swift as '@c @implementation func mismatch(_ x: UnsafeBufferPointer<CInt>) -> CInt'}}
// }}
public func mismatch(_ x: UnsafeBufferPointer<CInt>) -> Bool {
  return x.count > 0
}

// FIXME: add note about noescape
@c @implementation
// expected-error@+3{{'@implementation' global function 'escapability_mismatch' parameter 1 has type 'Span<CInt>' (aka 'Span<Int32>'), but the matching C declaration requires 'UnsafeBufferPointer<CInt>' (aka 'UnsafeBufferPointer<Int32>')}} {{children:
//   expected-note@#escapability_mismatch{{'escapability_mismatch' can be implemented in Swift as '@c @implementation func escapability_mismatch(_ x: UnsafeBufferPointer<CInt>)'}}
// }}
public func escapability_mismatch(_ x: Span<CInt>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'ownership_mismatch' parameter 1 is declared 'borrowing', but the matching C declaration requires 'inout'}} {{children:
//   expected-note@#ownership_mismatch{{'ownership_mismatch' can be implemented in Swift as '@c @implementation func ownership_mismatch(_ x: inout MutableSpan<CInt>)'}}
// }}
public func ownership_mismatch(_ x: borrowing MutableSpan<CInt>) {}


@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'unannotated' to a C signature}} {{children:
//   expected-note@#unannotated{{no safe-interop signature can be derived from the declaration of 'unannotated'}}
// }}
public func unannotated(_ p: UnsafeBufferPointer<CInt>, _ len: CInt) {}

// FIXME: look up other functions with the same base name and diagnose further
@c @implementation
// expected-error@+3{{'@implementation' global function 'unelided_count' has 2 parameters, but the matching C declaration requires 1}} {{children:
//   expected-note@#unelided_count{{'unelided_count' can be implemented in Swift as '@c @implementation func unelided_count(_ x: Span<Cell<CInt>>)'}}
// }}
public func unelided_count(_ x: Span<Cell<CInt>>, _ len: CInt) {}

// FIXME: add return buffer support
@c @implementation
// expected-error@+1{{safe-interop '@implementation' of global function 'buffer_return' does not yet support a safe-interop result type 'UnsafeBufferPointer<CInt>' (aka 'UnsafeBufferPointer<Int32>')}}
public func buffer_return(_ x: UnsafeBufferPointer<CInt>) -> UnsafeBufferPointer<CInt> {}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __noescape __attribute__((noescape))

int mismatch(const int *__counted_by(len) x, int len); // #mismatch
// expected-expansion@-1:53{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func mismatch(_ x: UnsafeBufferPointer<CInt>) -> CInt {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe mismatch(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void escapability_mismatch(const int *__counted_by(len) x, int len); // #escapability_mismatch
// expected-expansion@-1:67{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func escapability_mismatch(_ x: UnsafeBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe escapability_mismatch(x.baseAddress, len)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// `restrict`, so that the parameter is an `inout MutableSpan`.
void ownership_mismatch(int *__restrict__ _Nonnull __counted_by(len) __noescape x, int len); // #ownership_mismatch
// expected-expansion@-1:91{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(x: copy x) @_disfavoredOverload public func ownership_mismatch(_ x: inout MutableSpan<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe ownership_mismatch(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void unannotated(int *p, int len); // #unannotated

void unelided_count(const int * _Nonnull __counted_by(len) __noescape x, int len); // #unelided_count
// expected-expansion@-1:81{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func unelided_count(_ x: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    let _xPtr = x.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(x)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe unelided_count(_xPtr.baseAddress!, len)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

const int * _Nonnull __counted_by(len) buffer_return(const int * _Nonnull __counted_by(len) x, int len);
// expected-expansion@-1:103{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func buffer_return(_ x: UnsafeBufferPointer<CInt>) -> UnsafeBufferPointer<CInt> {|}}
//   expected-remark@3{{macro content: |    let len = CInt(exactly: x.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe UnsafeBufferPointer<CInt>(start: unsafe buffer_return(x.baseAddress!, len), count: Int(len))|}}
//   expected-remark@5{{macro content: |}|}}
// }}
