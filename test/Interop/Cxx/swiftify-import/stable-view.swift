// REQUIRES: std_span
// REQUIRES: swift_feature_SafeInteropWrappers
// REQUIRES: swift_feature_Cells
// REQUIRES: swift_feature_Lifetimes

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// SWIFT_STABLE_VIEW makes functions whose return value depends on a foreign
// reference type eligible for wrappers returning Span<[Mutable]Cell<T>> and
// Ref<[Mutable]Cell<T>>.
// FIXME: enable -eager-macro-checking once imported functions with FRTs inherit FRT availability rdar://175799573
// RUN: %target-swift-frontend -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -enable-experimental-feature Cells -enable-experimental-feature Lifetimes \
// RUN:   -strict-memory-safety -Xcc -Werror %t%{fs-sep}test.swift \
// RUN:   -verify -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}stable-view.h -Rmacro-expansions -verify-ignore-macro-note \
// RUN:   -verify-additional-prefix cells- -verify-additional-prefix ref-

// The legacy SafeInteropWrappers feature returns spans that are not wrapped in
// cells, which C++ could mutate through an alias, so they still get no wrapper.
// RUN: %target-swift-frontend -typecheck -plugin-path %swift-plugin-dir -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -enable-experimental-feature SafeInteropWrappers -enable-experimental-feature Cells -enable-experimental-feature Lifetimes \
// RUN:   -Xcc -Werror %t%{fs-sep}test.swift -D LEGACY \
// RUN:   -verify -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}stable-view.h -Rmacro-expansions -verify-ignore-macro-note \
// RUN:   -verify-additional-prefix legacy- -verify-additional-prefix ref-

// FIXME: this is a separate run because, in the same module as the wrappers
// returning Ref, emitting SIL for a call to a wrapper with a span parameter
// leaves the Ref wrappers without a body.
// RUN: %target-swift-frontend -typecheck -plugin-path %swift-plugin-dir -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -enable-experimental-feature Cells -enable-experimental-feature Lifetimes \
// RUN:   -strict-memory-safety -Xcc -Werror %t%{fs-sep}mixed.swift \
// RUN:   -verify -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}stable-view.h -Rmacro-expansions -verify-ignore-macro-note \
// RUN:   -verify-additional-prefix mixed-
//--- Inputs/module.modulemap
module StableView {
  header "stable-view.h"
  requires cplusplus
}

//--- Inputs/stable-view.h
#pragma once

#include <span>
#include <swift/bridging>

using IntSpan = std::span<int>;
using ConstIntSpan = std::span<const int>;

struct SWIFT_IMMORTAL_REFERENCE RefCounted {
  int data[4] = {1, 2, 3, 4};

  // expected-cells-expansion@+8:15{{
  //   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
  //   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_addressableSelf @_lifetime(borrow self) @_disfavoredOverload|}}
  //   expected-cells-remark@3{{macro content: |public borrowing final func view() -> Span<Swift::MutableCell<CInt>> {|}}
  //   expected-cells-remark@4{{macro content: |    let _resultValue = unsafe view()|}}
  //   expected-cells-remark@5{{macro content: |    return unsafe _swiftifyOverrideLifetime(Span(_unsafeElements: UnsafeBufferPointer(start: UnsafeRawPointer(_resultValue.data() as UnsafeMutablePointer<CInt>?)?.assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: Int(_resultValue.size()))), copying: ())|}}
  //   expected-cells-remark@6{{macro content: |}|}}
  // }}
  IntSpan view() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return IntSpan(data, 4); }

  // expected-cells-expansion@+8:21{{
  //   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
  //   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_addressableSelf @_lifetime(borrow self) @_disfavoredOverload|}}
  //   expected-cells-remark@3{{macro content: |public borrowing final func cview() -> Span<Swift::Cell<CInt>> {|}}
  //   expected-cells-remark@4{{macro content: |    let _resultValue = unsafe cview()|}}
  //   expected-cells-remark@5{{macro content: |    return unsafe _swiftifyOverrideLifetime(Span(_unsafeElements: UnsafeBufferPointer(start: UnsafeRawPointer(_resultValue.data() as UnsafePointer<CInt>?)?.assumingMemoryBound(to: Swift::Cell<CInt>.self), count: Int(_resultValue.size()))), copying: ())|}}
  //   expected-cells-remark@6{{macro content: |}|}}
  // }}
  ConstIntSpan cview() const [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return ConstIntSpan(data, 4); }

  // References are wrapped in cells in both configurations.
  // expected-ref-expansion@+7:11{{
  //   expected-ref-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
  //   expected-ref-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(anyAppleOS 26.0, *) @_addressableSelf @_lifetime(borrow self) @_disfavoredOverload|}}
  //   expected-ref-remark@3{{macro content: |public borrowing final func ref() -> Swift::Ref<Swift::MutableCell<CInt>> {|}}
  //   expected-ref-remark@4{{macro content: |    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe ref()).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())|}}
  //   expected-ref-remark@5{{macro content: |}|}}
  // }}
  int &ref() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data[0]; }

  // expected-ref-expansion@+7:18{{
  //   expected-ref-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
  //   expected-ref-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(anyAppleOS 26.0, *) @_addressableSelf @_lifetime(borrow self) @_disfavoredOverload|}}
  //   expected-ref-remark@3{{macro content: |public borrowing final func cref() -> Swift::Ref<Swift::Cell<CInt>> {|}}
  //   expected-ref-remark@4{{macro content: |    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe cref()).assumingMemoryBound(to: Swift::Cell<CInt>.self), borrowing: ()), copying: ())|}}
  //   expected-ref-remark@5{{macro content: |}|}}
  // }}
  const int &cref() const [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data[0]; }

  // The legacy mode ignores the dependence on a class, so the return value is
  // not tied to the instance.
  // expected-cells-expansion@+19:50{{
  //   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
  //   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_addressableSelf @_lifetime(borrow self) @_disfavoredOverload|}}
  //   expected-cells-remark@3{{macro content: |public borrowing final func counted() -> Span<Swift::MutableCell<CInt>> {|}}
  //   expected-cells-remark@4{{macro content: |    let _resultValue: UnsafeMutablePointer<CInt>? = unsafe counted()|}}
  //   expected-cells-remark@5{{macro content: |    if unsafe _resultValue == nil {|}}
  //   expected-cells-remark@6{{macro content: |      precondition(CInt(4) == 0, "counted_by may only be null if count is 0 (unlike counted_by_or_null)")|}}
  //   expected-cells-remark@7{{macro content: |      return Span<Swift::MutableCell<CInt>>()|}}
  //   expected-cells-remark@8{{macro content: |    }|}}
  //   expected-cells-remark@9{{macro content: |    return unsafe _swiftifyOverrideLifetime(Span<Swift::MutableCell<CInt>>(_unsafeStart: UnsafeRawPointer(_resultValue!).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: Int(CInt(4))), copying: ())|}}
  //   expected-cells-remark@10{{macro content: |}|}}
  // }}
  // expected-legacy-expansion@+7:50{{
  //   expected-legacy-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
  //   expected-legacy-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload|}}
  //   expected-legacy-remark@3{{macro content: |public borrowing final func counted() -> UnsafeMutableBufferPointer<CInt> {|}}
  //   expected-legacy-remark@4{{macro content: |    return unsafe UnsafeMutableBufferPointer<CInt>(start: unsafe counted(), count: Int(CInt(4)))|}}
  //   expected-legacy-remark@5{{macro content: |}|}}
  // }}
  int *__attribute__((__counted_by__(4))) counted() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data; }

  // expected-cells-expansion@+19:57{{
  //   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
  //   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_addressableSelf @_lifetime(borrow self) @_disfavoredOverload|}}
  //   expected-cells-remark@3{{macro content: |public borrowing final func ccounted() -> Span<Swift::Cell<CInt>> {|}}
  //   expected-cells-remark@4{{macro content: |    let _resultValue: UnsafePointer<CInt>? = unsafe ccounted()|}}
  //   expected-cells-remark@5{{macro content: |    if unsafe _resultValue == nil {|}}
  //   expected-cells-remark@6{{macro content: |      precondition(CInt(4) == 0, "counted_by may only be null if count is 0 (unlike counted_by_or_null)")|}}
  //   expected-cells-remark@7{{macro content: |      return Span<Swift::Cell<CInt>>()|}}
  //   expected-cells-remark@8{{macro content: |    }|}}
  //   expected-cells-remark@9{{macro content: |    return unsafe _swiftifyOverrideLifetime(Span<Swift::Cell<CInt>>(_unsafeStart: UnsafeRawPointer(_resultValue!).assumingMemoryBound(to: Swift::Cell<CInt>.self), count: Int(CInt(4))), copying: ())|}}
  //   expected-cells-remark@10{{macro content: |}|}}
  // }}
  // expected-legacy-expansion@+7:57{{
  //   expected-legacy-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
  //   expected-legacy-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload|}}
  //   expected-legacy-remark@3{{macro content: |public borrowing final func ccounted() -> UnsafeBufferPointer<CInt> {|}}
  //   expected-legacy-remark@4{{macro content: |    return unsafe UnsafeBufferPointer<CInt>(start: unsafe ccounted(), count: Int(CInt(4)))|}}
  //   expected-legacy-remark@5{{macro content: |}|}}
  // }}
  const int *__attribute__((__counted_by__(4))) ccounted() const [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data; }

  // Without the annotation, a dependence on a foreign reference type gets no
  // wrapper.
  IntSpan unannotated() [[clang::lifetimebound]] { return IntSpan(data, 4); }
  int &unannotatedRef() [[clang::lifetimebound]] { return data[0]; }
};

// expected-cells-expansion@+7:37{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(borrow r) @_disfavoredOverload public func viewPtr(_ r: RefCounted!) -> Span<Swift::MutableCell<CInt>> {|}}
//   expected-cells-remark@3{{macro content: |    let _resultValue = unsafe viewPtr(r)|}}
//   expected-cells-remark@4{{macro content: |    return unsafe _swiftifyOverrideLifetime(Span(_unsafeElements: UnsafeBufferPointer(start: UnsafeRawPointer(_resultValue.data() as UnsafeMutablePointer<CInt>?)?.assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: Int(_resultValue.size()))), copying: ())|}}
//   expected-cells-remark@5{{macro content: |}|}}
// }}
inline IntSpan viewPtr(RefCounted *r [[clang::lifetimebound]]) SWIFT_STABLE_VIEW { return r->view(); }

// expected-cells-expansion@+7:37{{
//   expected-cells-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-cells-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(borrow r) @_disfavoredOverload public func viewRef(_ r: borrowing @_addressable RefCounted) -> Span<Swift::MutableCell<CInt>> {|}}
//   expected-cells-remark@3{{macro content: |    let _resultValue = unsafe viewRef(r)|}}
//   expected-cells-remark@4{{macro content: |    return unsafe _swiftifyOverrideLifetime(Span(_unsafeElements: UnsafeBufferPointer(start: UnsafeRawPointer(_resultValue.data() as UnsafeMutablePointer<CInt>?)?.assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: Int(_resultValue.size()))), copying: ())|}}
//   expected-cells-remark@5{{macro content: |}|}}
// }}
inline IntSpan viewRef(RefCounted &r [[clang::lifetimebound]]) SWIFT_STABLE_VIEW { return r.view(); }

// A pointer to a foreign reference type is imported as an optional class, which
// is just as shared.
inline IntSpan unannotatedPtr(RefCounted *r [[clang::lifetimebound]]) { return r->view(); }

// The return value also depends on the span. The legacy mode drops the
// dependence on the class, so a wrapper would tie the return value to the span
// alone; it gets no wrapper instead.
// expected-mixed-expansion@+9:75{{
//   expected-mixed-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-mixed-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(borrow r, copy s) @_lifetime(s: copy s) @_disfavoredOverload public func viewMixed(_ r: RefCounted!, _ s: inout MutableSpan<CInt>) -> Span<Swift::MutableCell<CInt>> {|}}
//   expected-mixed-remark@3{{macro content: |    let _resultValue = s.withUnsafeMutableBufferPointer { _sPtr in|}}
//   expected-mixed-remark@4{{macro content: |      return unsafe viewMixed(r, IntSpan(_sPtr))|}}
//   expected-mixed-remark@5{{macro content: |    }|}}
//   expected-mixed-remark@6{{macro content: |    return unsafe _swiftifyOverrideLifetime(Span(_unsafeElements: UnsafeBufferPointer(start: UnsafeRawPointer(_resultValue.data() as UnsafeMutablePointer<CInt>?)?.assumingMemoryBound(to: Swift::MutableCell<CInt>.self), count: Int(_resultValue.size()))), copying: ())|}}
//   expected-mixed-remark@7{{macro content: |}|}}
// }}
inline IntSpan viewMixed(RefCounted *r [[clang::lifetimebound]], IntSpan s [[clang::lifetimebound]]) SWIFT_STABLE_VIEW { return r->view(); }
inline IntSpan unannotatedMixed(RefCounted *r [[clang::lifetimebound]], IntSpan s [[clang::lifetimebound]]) { return r->view(); }

//--- mixed.swift
import StableView

@available(SwiftStdlib 5.8, *)
func mixed(_ r: RefCounted, _ ms: inout MutableSpan<CInt>) {
  let m: Span<MutableCell<CInt>> = viewMixed(r, &ms)
  _ = m.count
}

//--- test.swift
import StableView

// Macros on imported functions are only expanded when the functions are looked
// up, so each configuration uses all of them.
@available(SwiftStdlib 5.8, *)
func unwrapped(_ r: RefCounted, _ s: IntSpan) {
  let _: IntSpan = unsafe r.unannotated()
  let _: UnsafeMutablePointer<CInt> = unsafe r.unannotatedRef()
  let _: IntSpan = unsafe unannotatedPtr(r)
  let _: IntSpan = unsafe unannotatedMixed(r, s)
}

#if LEGACY
@available(SwiftStdlib 5.8, *)
func test(_ r: RefCounted, _ s: IntSpan) {
  let _: IntSpan = r.view()
  let _: ConstIntSpan = r.cview()
  let _: UnsafeMutablePointer<CInt>! = unsafe r.counted()
  let _: UnsafePointer<CInt>! = unsafe r.ccounted()
  let _: IntSpan = unsafe viewPtr(r)
  let _: IntSpan = unsafe viewRef(r)
  let _: IntSpan = unsafe viewMixed(r, s)
}
#else
@available(SwiftStdlib 5.8, *)
func test(_ r: RefCounted) { // expected-cells-note {{it depends on the lifetime of argument 'r'}}
  let s: Span<MutableCell<CInt>> = r.view()
  s[0].value = 10
  let c: Span<Cell<CInt>> = r.cview()
  _ = c[0].value
  let n: Span<MutableCell<CInt>> = r.counted()
  n[1].value = 20
  let cn: Span<Cell<CInt>> = r.ccounted()
  _ = cn[1].value
  let p: Span<MutableCell<CInt>> = viewPtr(r) // expected-cells-error {{lifetime-dependent variable 'p' escapes its scope}}
  _ = p.count // expected-cells-note {{this use of the lifetime-dependent value is out of scope}}
  let q: Span<MutableCell<CInt>> = viewRef(r)
  _ = q.count
}
#endif

@available(SwiftStdlib 6.2, *)
func ref(_ r: RefCounted) {
  let x: Ref<MutableCell<CInt>> = r.ref()
  x.value.value = 30
  let y: Ref<Cell<CInt>> = r.cref()
  _ = y.value.value
}
