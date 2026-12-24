// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// A safe implementation is a Swift function, so it has a Swift USR, both at
// its definition and at calls to it from Swift. The peer that
// `_AddSafeFFImplPeer` generates implements the C function, so it has the USR
// clang gives that function (#95193).
// RUN: %target-swift-ide-test -print-indexed-symbols -source-filename %t/Lib.swift -I %t \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl -plugin-path %swift-plugin-dir \
// RUN:   | %FileCheck %s

// The peer's USR matches the C declaration's.
// RUN: c-index-test core -print-source-symbols -- -x c %t/header.h | %FileCheck %s -check-prefix=CLANG

//--- module.modulemap
module CHeader {
  header "header.h"
}

//--- header.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __noescape __attribute__((__noescape__))

// `restrict`, so that the implementation takes a `Span<CInt>`, like the
// safe wrapper.
int foo(const int *__restrict__ _Nonnull __counted_by(n) __noescape x, int n);

// CLANG: function/C | foo | c:@F@foo |

//--- Lib.swift
import CHeader

// The safe function has a Swift USR. The peer, which the index reports at the
// same location, has the C function's USR and calls the safe function.
// CHECK: [[@LINE+4]]:13 | function(public)/Swift | foo(_:) | [[SAFE_USR:s:14swift_ide_test3fooys5Int32Vs4SpanVyADGF]] | Def
// CHECK: [[@LINE+3]]:13 | function(public)/Swift | foo(_:_:) | c:@F@foo | Def,Impl
// CHECK: [[@LINE+2]]:13 | function/Swift | foo(_:) | [[SAFE_USR]] | Ref,Call,Impl
@c @implementation
public func foo(_ x: Span<CInt>) -> CInt { 0 }

// A Swift call to the safe function references its Swift USR.
// CHECK: [[@LINE+1]]:46 | function/Swift | foo(_:) | [[SAFE_USR]] | Ref,Call
public func useIt(_ s: Span<CInt>) -> CInt { foo(s) }
