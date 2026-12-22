// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl
// REQUIRES: swift_feature_SafeInteropCellSpanParameters
// REQUIRES: swift_feature_Cells

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// `@_AddSafeFFImplPeer` is not supported together with
// SafeInteropCellSpanParameters yet, with which the safe wrapper may take
// Span<[Mutable]Cell<T>> parameters too.
// RUN: %target-swift-frontend -strict-memory-safety -verify -emit-module -o %t -plugin-path %swift-plugin-dir \
// RUN:   -Xcc -Wno-nullability-completeness %t/test.swift -import-bridging-header %t/test.h \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -enable-experimental-feature SafeInteropCellSpanParameters -enable-experimental-feature Cells

//--- test.swift
// expected-error@+2{{safe-interop '@implementation' of global function 'mspan' is not yet supported with experimental feature 'SafeInteropCellSpanParameters'}}
@c @implementation
public func mspan(_ x: Span<MutableCell<CInt>>) {}

// expected-error@+2{{safe-interop '@implementation' of global function 'span' is not yet supported with experimental feature 'SafeInteropCellSpanParameters'}}
@c @implementation
public func span(_ x: Span<CInt>) {}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __noescape __attribute__((noescape))

void mspan(int *__counted_by(len) __noescape x, int len);
void span(const int *__restrict__ __counted_by(len) __noescape x, int len);
