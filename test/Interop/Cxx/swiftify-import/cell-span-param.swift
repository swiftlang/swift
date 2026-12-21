// REQUIRES: std_span
// REQUIRES: swift_feature_SafeInteropCellSpanParameters
// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_feature_Cells
// REQUIRES: swift_feature_SafeInteropWrappers

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// With SafeInteropCellSpanParameters, noescape span parameters that no lifetime
// dependence is derived from are exposed as Span<[Mutable]Cell<T>>.
// RUN: %target-swift-frontend -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -enable-experimental-feature SafeInteropCellSpanParameters -enable-experimental-feature Cells -enable-experimental-feature Lifetimes \
// RUN:   -strict-memory-safety -warnings-as-errors -Xcc -Werror %t%{fs-sep}test.swift -eager-macro-checking \
// RUN:   -verify -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}cell-span-param.h -Rmacro-expansions -verify-ignore-macro-note \
// RUN:   -verify-additional-prefix cells-

// Without it, the parameters keep [inout Mutable]Span<T>.
// RUN: %target-swift-frontend -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -enable-experimental-feature Lifetimes -strict-memory-safety -warnings-as-errors -Xcc -Werror %t%{fs-sep}test.swift -D NO_CELLS

// So does SafeInteropCellSpanParameters without the Cells feature.
// RUN: %target-swift-frontend -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -enable-experimental-feature SafeInteropCellSpanParameters -enable-experimental-feature Lifetimes \
// RUN:   -strict-memory-safety -warnings-as-errors -Xcc -Werror %t%{fs-sep}test.swift -D NO_CELLS

// The legacy SafeInteropWrappers feature also keeps [inout Mutable]Span<T>.
// RUN: %target-swift-frontend -typecheck -plugin-path %swift-plugin-dir -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -enable-experimental-feature SafeInteropCellSpanParameters -enable-experimental-feature Cells -enable-experimental-feature SafeInteropWrappers -enable-experimental-feature Lifetimes \
// RUN:   -Xcc -Werror %t%{fs-sep}test.swift -D NO_CELLS

//--- Inputs/module.modulemap
module CellSpanParam {
  header "cell-span-param.h"
  requires cplusplus
}

//--- Inputs/cell-span-param.h
#pragma once

// Spell out the attributes instead of using ptrcheck.h's __counted_by: on Linux,
// newer kernel headers define an empty __counted_by that the std module
// exports, and it can win over ptrcheck.h's definition.
#include <span>

using IntSpan = std::span<int>;
using ConstIntSpan = std::span<const int>;

struct Container {
  int data[4] = {1, 2, 3, 4};
  IntSpan view() [[clang::lifetimebound]] { return IntSpan(data, 4); }
};

inline void mutableCounted(int *__attribute__((__counted_by__(n))) p [[clang::noescape]], int n) {}
// expected-cells-expansion@-1:96{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func mutableCounted(_ p: Span<Swift::MutableCell<CInt>>) {|}}
//   expected-cells-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-cells-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-cells-remark@5{{macro content: |        unsafe $0|}}
//   expected-cells-remark@6{{macro content: |    }|}}
//   expected-cells-remark@7{{macro content: |    defer {|}}
//   expected-cells-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-cells-remark@9{{macro content: |    }|}}
//   expected-cells-remark@10{{macro content: |    return unsafe mutableCounted(UnsafeMutableRawPointer(mutating: _pPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), n)|}}
//   expected-cells-remark@11{{macro content: |}|}}
// }}

inline void constCounted(const int *__attribute__((__counted_by__(n))) p [[clang::noescape]], int n) {}
// expected-cells-expansion@-1:100{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func constCounted(_ p: Span<Swift::Cell<CInt>>) {|}}
//   expected-cells-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-cells-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-cells-remark@5{{macro content: |        unsafe $0|}}
//   expected-cells-remark@6{{macro content: |    }|}}
//   expected-cells-remark@7{{macro content: |    defer {|}}
//   expected-cells-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-cells-remark@9{{macro content: |    }|}}
//   expected-cells-remark@10{{macro content: |    return unsafe constCounted(UnsafeRawPointer(_pPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), n)|}}
//   expected-cells-remark@11{{macro content: |}|}}
// }}

inline void countedOrNull(int *__attribute__((__counted_by_or_null__(n))) p [[clang::noescape]], int n) {}
// expected-cells-expansion@-1:103{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func countedOrNull(_ p: Span<Swift::MutableCell<CInt>>) {|}}
//   expected-cells-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-cells-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-cells-remark@5{{macro content: |        unsafe $0|}}
//   expected-cells-remark@6{{macro content: |    }|}}
//   expected-cells-remark@7{{macro content: |    defer {|}}
//   expected-cells-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-cells-remark@9{{macro content: |    }|}}
//   expected-cells-remark@10{{macro content: |    return unsafe countedOrNull(UnsafeMutableRawPointer(mutating: _pPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), n)|}}
//   expected-cells-remark@11{{macro content: |}|}}
// }}

inline void mutableStdSpan(IntSpan s [[clang::noescape]]) {}
// expected-cells-expansion@-1:37{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func mutableStdSpan(_ s: Span<Swift::MutableCell<CInt>>) {|}}
//   expected-cells-remark@3{{macro content: |    let _sPtr = s.withUnsafeBufferPointer {|}}
//   expected-cells-remark@4{{macro content: |        unsafe $0|}}
//   expected-cells-remark@5{{macro content: |    }|}}
//   expected-cells-remark@6{{macro content: |    defer {|}}
//   expected-cells-remark@7{{macro content: |        _fixLifetime(s)|}}
//   expected-cells-remark@8{{macro content: |    }|}}
//   expected-cells-remark@9{{macro content: |    return unsafe mutableStdSpan(IntSpan(UnsafeMutableBufferPointer<CInt>(start: UnsafeMutableRawPointer(mutating: _sPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), count: _sPtr.count)))|}}
//   expected-cells-remark@10{{macro content: |}|}}
// }}

inline void constStdSpan(ConstIntSpan s [[clang::noescape]]) {}
// expected-cells-expansion@-1:40{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func constStdSpan(_ s: Span<Swift::Cell<CInt>>) {|}}
//   expected-cells-remark@3{{macro content: |    let _sPtr = s.withUnsafeBufferPointer {|}}
//   expected-cells-remark@4{{macro content: |        unsafe $0|}}
//   expected-cells-remark@5{{macro content: |    }|}}
//   expected-cells-remark@6{{macro content: |    defer {|}}
//   expected-cells-remark@7{{macro content: |        _fixLifetime(s)|}}
//   expected-cells-remark@8{{macro content: |    }|}}
//   expected-cells-remark@9{{macro content: |    return unsafe constStdSpan(ConstIntSpan(UnsafeBufferPointer<CInt>(start: UnsafeRawPointer(_sPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), count: _sPtr.count)))|}}
//   expected-cells-remark@10{{macro content: |}|}}
// }}

// restrict pointers rule out aliasing, so they keep [inout Mutable]Span<T>. The
// Darwin SDK defines `__restrict` away in C++, so use `__restrict__`.
inline void restrictCounted(int *__restrict__ __attribute__((__counted_by__(n))) p [[clang::noescape]], int n) {}
// expected-cells-expansion@-1:110{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func restrictCounted(_ p: inout MutableSpan<CInt>) {|}}
//   expected-cells-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-cells-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBufferPointer {|}}
//   expected-cells-remark@5{{macro content: |        unsafe $0|}}
//   expected-cells-remark@6{{macro content: |    }|}}
//   expected-cells-remark@7{{macro content: |    defer {|}}
//   expected-cells-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-cells-remark@9{{macro content: |    }|}}
//   expected-cells-remark@10{{macro content: |    return unsafe restrictCounted(_pPtr.baseAddress, n)|}}
//   expected-cells-remark@11{{macro content: |}|}}
// }}

inline void constRestrictCounted(const int *__restrict__ __attribute__((__counted_by__(n))) p [[clang::noescape]], int n) {}
// expected-cells-expansion@-1:121{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func constRestrictCounted(_ p: Span<CInt>) {|}}
//   expected-cells-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-cells-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-cells-remark@5{{macro content: |        unsafe $0|}}
//   expected-cells-remark@6{{macro content: |    }|}}
//   expected-cells-remark@7{{macro content: |    defer {|}}
//   expected-cells-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-cells-remark@9{{macro content: |    }|}}
//   expected-cells-remark@10{{macro content: |    return unsafe constRestrictCounted(_pPtr.baseAddress, n)|}}
//   expected-cells-remark@11{{macro content: |}|}}
// }}

// There is no Cell-based raw span.
inline void sizedBy(void *__attribute__((__sized_by__(n))) p [[clang::noescape]], int n) {}
// expected-cells-expansion@-1:88{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func sizedBy(_ p: inout MutableRawSpan) {|}}
//   expected-cells-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-cells-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBytes {|}}
//   expected-cells-remark@5{{macro content: |        unsafe $0|}}
//   expected-cells-remark@6{{macro content: |    }|}}
//   expected-cells-remark@7{{macro content: |    defer {|}}
//   expected-cells-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-cells-remark@9{{macro content: |    }|}}
//   expected-cells-remark@10{{macro content: |    return unsafe sizedBy(_pPtr.baseAddress, n)|}}
//   expected-cells-remark@11{{macro content: |}|}}
// }}

// The return value has a lifetime dependence on the parameter, so the parameter
// is not a Cell span.
inline int *__attribute__((__counted_by__(n))) forward(int *__attribute__((__counted_by__(n))) p [[clang::lifetimebound]], int n) { return p; }
// expected-cells-expansion@-1:129{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(copy p) @_lifetime(p: copy p) @_disfavoredOverload public func forward(_ p: inout MutableSpan<CInt>) -> Span<Swift::MutableCell<CInt>> {|}}
//   expected-cells-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-cells-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBufferPointer {|}}
//   expected-cells-remark@5{{macro content: |        unsafe $0|}}
//   expected-cells-remark@6{{macro content: |    }|}}
//   expected-cells-remark@7{{macro content: |    defer {|}}
//   expected-cells-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-cells-remark@9{{macro content: |    }|}}
//   expected-cells-remark@10{{macro content: |    let _resultValue: UnsafeMutablePointer<CInt>? = unsafe forward(_pPtr.baseAddress, n)|}}
//   expected-cells-remark@11{{macro content: |    if unsafe _resultValue == nil {|}}
//   expected-cells-remark@12{{macro content: |      precondition(n == 0, "counted_by may only be null if count is 0 (unlike counted_by_or_null)")|}}
//   expected-cells-remark@13{{macro content: |      return Span<Swift::MutableCell<CInt>>()|}}
//   expected-cells-remark@14{{macro content: |    }|}}
//   expected-cells-remark@15{{macro content: |    return unsafe _swiftifyOverrideLifetime(Span<Swift::MutableCell<CInt>>(_unsafeStart: UnsafeRawPointer(_resultValue!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: Int(n)), copying: ())|}}
//   expected-cells-remark@16{{macro content: |}|}}
// }}

// The return value has a lifetime dependence on the noescape parameter, so the
// parameter is not a Cell span either.
inline int *__attribute__((__counted_by__(n))) forwardNoescape(int *__attribute__((__counted_by__(n))) p [[clang::noescape]] [[clang::lifetimebound]], int n) { return p; }
// expected-cells-expansion@-1:157{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(copy p) @_lifetime(p: copy p) @_disfavoredOverload public func forwardNoescape(_ p: inout MutableSpan<CInt>) -> Span<Swift::MutableCell<CInt>> {|}}
//   expected-cells-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-cells-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBufferPointer {|}}
//   expected-cells-remark@5{{macro content: |        unsafe $0|}}
//   expected-cells-remark@6{{macro content: |    }|}}
//   expected-cells-remark@7{{macro content: |    defer {|}}
//   expected-cells-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-cells-remark@9{{macro content: |    }|}}
//   expected-cells-remark@10{{macro content: |    let _resultValue: UnsafeMutablePointer<CInt>? = unsafe forwardNoescape(_pPtr.baseAddress, n)|}}
//   expected-cells-remark@11{{macro content: |    if unsafe _resultValue == nil {|}}
//   expected-cells-remark@12{{macro content: |      precondition(n == 0, "counted_by may only be null if count is 0 (unlike counted_by_or_null)")|}}
//   expected-cells-remark@13{{macro content: |      return Span<Swift::MutableCell<CInt>>()|}}
//   expected-cells-remark@14{{macro content: |    }|}}
//   expected-cells-remark@15{{macro content: |    return unsafe _swiftifyOverrideLifetime(Span<Swift::MutableCell<CInt>>(_unsafeStart: UnsafeRawPointer(_resultValue!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: Int(n)), copying: ())|}}
//   expected-cells-remark@16{{macro content: |}|}}
// }}

// The return value has a lifetime dependence on `c`, not on the span parameter.
inline IntSpan withSpanParam(IntSpan s [[clang::noescape]], Container &c [[clang::lifetimebound]]) { return c.view(); }
// expected-cells-expansion@-1:73{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(&c) @_disfavoredOverload public func withSpanParam(_ s: Span<Swift::MutableCell<CInt>>, _ c: inout Container) -> Span<Swift::MutableCell<CInt>> {|}}
//   expected-cells-remark@3{{macro content: |    let _sPtr = s.withUnsafeBufferPointer {|}}
//   expected-cells-remark@4{{macro content: |        unsafe $0|}}
//   expected-cells-remark@5{{macro content: |    }|}}
//   expected-cells-remark@6{{macro content: |    defer {|}}
//   expected-cells-remark@7{{macro content: |        _fixLifetime(s)|}}
//   expected-cells-remark@8{{macro content: |    }|}}
//   expected-cells-remark@9{{macro content: |    let _resultValue = unsafe withSpanParam(IntSpan(UnsafeMutableBufferPointer<CInt>(start: UnsafeMutableRawPointer(mutating: _sPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), count: _sPtr.count)), &c)|}}
//   expected-cells-remark@10{{macro content: |    return unsafe _swiftifyOverrideLifetime(Span(_unsafeElements: UnsafeBufferPointer(start: UnsafeRawPointer(_resultValue.data() as UnsafeMutablePointer<CInt>?)?.assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: Int(_resultValue.size()))), copying: ())|}}
//   expected-cells-remark@11{{macro content: |}|}}
// }}

struct Methods {
  void counted(int *__attribute__((__counted_by__(n))) p [[clang::noescape]], int n) {}
// expected-cells-expansion@-1:84{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload|}}
//   expected-cells-remark@3{{macro content: |public mutating func counted(_ p: Span<Swift::MutableCell<CInt>>) {|}}
//   expected-cells-remark@4{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-cells-remark@5{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-cells-remark@6{{macro content: |        unsafe $0|}}
//   expected-cells-remark@7{{macro content: |    }|}}
//   expected-cells-remark@8{{macro content: |    defer {|}}
//   expected-cells-remark@9{{macro content: |        _fixLifetime(p)|}}
//   expected-cells-remark@10{{macro content: |    }|}}
//   expected-cells-remark@11{{macro content: |    return unsafe counted(UnsafeMutableRawPointer(mutating: _pPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), n)|}}
//   expected-cells-remark@12{{macro content: |}|}}
// }}
  void span(ConstIntSpan s [[clang::noescape]]) const {}
// expected-cells-expansion@-1:27{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload|}}
//   expected-cells-remark@3{{macro content: |public func span(_ s: Span<Swift::Cell<CInt>>) {|}}
//   expected-cells-remark@4{{macro content: |    let _sPtr = s.withUnsafeBufferPointer {|}}
//   expected-cells-remark@5{{macro content: |        unsafe $0|}}
//   expected-cells-remark@6{{macro content: |    }|}}
//   expected-cells-remark@7{{macro content: |    defer {|}}
//   expected-cells-remark@8{{macro content: |        _fixLifetime(s)|}}
//   expected-cells-remark@9{{macro content: |    }|}}
//   expected-cells-remark@10{{macro content: |    return unsafe span(ConstIntSpan(UnsafeBufferPointer<CInt>(start: UnsafeRawPointer(_sPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), count: _sPtr.count)))|}}
//   expected-cells-remark@11{{macro content: |}|}}
// }}
};

//--- test.swift
import CellSpanParam

// Macros on imported functions are only expanded when the functions are looked
// up, so each configuration uses all of them.
func useUnsafe(_ p: UnsafeMutablePointer<CInt>, _ c: inout Container, _ m: inout Methods) {
  unsafe mutableCounted(p, 1)
  unsafe constCounted(p, 1)
  unsafe countedOrNull(p, 1)
  unsafe mutableStdSpan(IntSpan())
  unsafe constStdSpan(ConstIntSpan())
  unsafe restrictCounted(p, 1)
  unsafe constRestrictCounted(p, 1)
  unsafe sizedBy(p, 1)
  let _: UnsafeMutablePointer<CInt>! = unsafe forward(p, 1)
  let _: UnsafeMutablePointer<CInt>! = unsafe forwardNoescape(p, 1)
  let _: IntSpan = unsafe withSpanParam(IntSpan(), &c)
  unsafe m.counted(p, 1)
  unsafe m.span(ConstIntSpan())
}

#if NO_CELLS
func useSafe(_ s: inout MutableSpan<CInt>, _ c: Span<CInt>, _ m: inout Methods) {
  mutableCounted(&s)
  constCounted(c)
  mutableStdSpan(&s)
  constStdSpan(c)
  m.counted(&s)
  m.span(c)
}
#else
func useSafe(_ s: Span<MutableCell<CInt>>, _ c: Span<Cell<CInt>>, _ r: inout MutableSpan<CInt>,
             _ m: inout Methods) {
  mutableCounted(s)
  // The same elements may be passed more than once.
  mutableCounted(s)
  constCounted(c)
  countedOrNull(s)
  mutableStdSpan(s)
  constStdSpan(c)
  restrictCounted(&r)
  constRestrictCounted(r.span)
  m.counted(s)
  m.span(c)
}
#endif
