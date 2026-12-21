// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

// With a constant count there's no count parameter to drop, so the
// _SwiftifyImport wrapper keeps the C function's full name, `foo4(_:)`. Looking
// up the C declaration that the safe implementation implements then finds the
// C function twice: directly, and through the wrapper, which is mapped back to
// it. It must only count as one candidate, so there's no ambiguity.

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))

void foo4(const int * _Nonnull __counted_by(4) p);
// expected-expansion@-1:49{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func foo4(_ p: UnsafeBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    if p.count != CInt(4) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("foo4", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure(CInt(4), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe foo4(p.baseAddress!)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

//--- test.swift
@c @implementation
public func foo4(_ p: UnsafeBufferPointer<CInt>) {}
// expected-expansion@-1:52{{
//   expected-remark@1{{macro content: |@c @implementation|}}
//   expected-remark@2{{macro content: |public func foo4(_ p: UnsafePointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let _count0 = Int(CInt(4))|}}
//   expected-remark@4{{macro content: |    precondition(_count0 >= 0, "buffer with negative count")|}}
//   expected-remark@5{{macro content: |    let _safeArg0 = unsafe UnsafeBufferPointer(start: p, count: _count0)|}}
//   expected-remark@6{{macro content: |    unsafe foo4(_safeArg0)|}}
//   expected-remark@7{{macro content: |}|}}
// }}
