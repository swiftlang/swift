// REQUIRES: swift_feature_SafeInteropWrappers
// REQUIRES: swift_feature_Cells
// REQUIRES: swift_feature_Lifetimes

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -I %t/Inputs -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature SafeInteropWrappers -enable-experimental-feature Cells -enable-experimental-feature Lifetimes \
// RUN:   -strict-memory-safety -warnings-as-errors -Xcc -Werror -Xcc -Wno-nullability-completeness %t/test.swift -verify -eager-macro-checking
// RUN: env SWIFT_BACKTRACE="" %target-swift-frontend -typecheck -plugin-path %swift-plugin-dir -I %t/Inputs -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature SafeInteropWrappers -enable-experimental-feature Cells -enable-experimental-feature Lifetimes \
// RUN:   -strict-memory-safety -Xcc -Werror -Xcc -Wno-nullability-completeness %t/test.swift -dump-macro-expansions 2>&1 | %FileCheck %s --match-full-lines --strict-whitespace --implicit-check-not __swiftmacro

// Wrappers borrowing from a C++ reference take it by address, so that the
// returned Ref points to the caller's value rather than to a temporary copy.
// RUN: %target-swift-frontend -emit-silgen -plugin-path %swift-plugin-dir -I %t/Inputs -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature SafeInteropWrappers -enable-experimental-feature Cells -enable-experimental-feature Lifetimes \
// RUN:   %t/test.swift -D SILGEN | %FileCheck %s --check-prefix=SIL
// SIL-DAG: sil {{.*}}@$sSC9constPick{{.*}} : $@convention(thin) (@in_guaranteed Int32) -> @lifetime(borrow address 0) @owned Ref<Cell<Int32>> {
// SIL-DAG: sil {{.*}}@$sSo7CounterV4cget{{.*}} : $@convention(method) (@in_guaranteed Counter) -> @lifetime(borrow address 0) @owned Ref<Cell<Int32>> {

// Without the Cells feature, no wrappers are generated for reference or __single return values.
// RUN: %target-swift-frontend -typecheck -plugin-path %swift-plugin-dir -I %t/Inputs -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature SafeInteropWrappers \
// RUN:   -strict-memory-safety -Xcc -Werror -Xcc -Wno-nullability-completeness %t/test.swift -D NO_CELLS -dump-macro-expansions 2>&1 | %FileCheck %s --check-prefix=NO-CELLS --allow-empty
// NO-CELLS-NOT: __swiftmacro

// CHECK-LABEL:@__swiftmacro_So4pick15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&a) @_disfavoredOverload public func pick(_ a: inout CInt, _ b: inout CInt) -> Swift::Ref<Swift::MutableCell<CInt>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe pick(&a, &b)).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So9constPick15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(borrow a) @_disfavoredOverload public func constPick(_ a: borrowing @_addressable CInt) -> Swift::Ref<Swift::Cell<CInt>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe constPick(a)).assumingMemoryBound(to: Swift::Cell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So7CounterV3get15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&self) @_disfavoredOverload
// CHECK-NEXT:public mutating func get() -> Swift::Ref<Swift::MutableCell<CInt>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe get()).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So7CounterV4cget15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_addressableSelf @_lifetime(borrow self) @_disfavoredOverload
// CHECK-NEXT:public borrowing func cget() -> Swift::Ref<Swift::Cell<CInt>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe cget()).assumingMemoryBound(to: Swift::Cell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So10counterRef15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&c) @_disfavoredOverload public func counterRef(_ c: inout Counter) -> Swift::Ref<Swift::MutableCell<Counter>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe counterRef(&c)).assumingMemoryBound(to: Swift::MutableCell<Counter>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So10typedefRef15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&a) @_disfavoredOverload public func typedefRef(_ a: inout CInt) -> Swift::Ref<Swift::MutableCell<CInt>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe typedefRef(&a)).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So9ContainerV5front15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&self) @_disfavoredOverload
// CHECK-NEXT:public mutating func front() -> Swift::Ref<Swift::MutableCell<Container.value_type>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe front()).assumingMemoryBound(to: Swift::MutableCell<Container.value_type>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So9ContainerV6cfront15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_addressableSelf @_lifetime(borrow self) @_disfavoredOverload
// CHECK-NEXT:public borrowing func cfront() -> Swift::Ref<Swift::Cell<Container.value_type>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe cfront()).assumingMemoryBound(to: Swift::Cell<Container.value_type>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So13SingleCounterV3get15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&self) @_disfavoredOverload
// CHECK-NEXT:public mutating func get() -> Swift::Ref<Swift::MutableCell<CInt>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe get()).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So13SingleCounterV4cget15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_addressableSelf @_lifetime(borrow self) @_disfavoredOverload
// CHECK-NEXT:public borrowing func cget() -> Swift::Ref<Swift::Cell<CInt>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe cget()).assumingMemoryBound(to: Swift::Cell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So13SingleCounterV9getOrNull15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&self) @_disfavoredOverload
// CHECK-NEXT:public mutating func getOrNull(_ b: CBool) -> Swift::Ref<Swift::MutableCell<CInt>>? {
// CHECK-NEXT:    guard let _resultValue = (unsafe getOrNull(b)) else {
// CHECK-NEXT:      return nil
// CHECK-NEXT:    }
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(_resultValue).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So13SingleCounterV11getNullable15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&self) @_disfavoredOverload
// CHECK-NEXT:public mutating func getNullable(_ b: CBool) -> Swift::Ref<Swift::MutableCell<CInt>>? {
// CHECK-NEXT:    guard let _resultValue = (unsafe getNullable(b)) else {
// CHECK-NEXT:      return nil
// CHECK-NEXT:    }
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(_resultValue).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So13SingleCounterV14getUnspecified15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&self) @_disfavoredOverload
// CHECK-NEXT:public mutating func getUnspecified() -> Swift::Ref<Swift::MutableCell<CInt>>? {
// CHECK-NEXT:    guard let _resultValue = (unsafe getUnspecified()) else {
// CHECK-NEXT:      return nil
// CHECK-NEXT:    }
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(_resultValue).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So0018HolderCInt_tGJAcCaV3get15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&self) @_disfavoredOverload
// CHECK-NEXT:public mutating func get() -> Swift::Ref<Swift::MutableCell<CInt>>? {
// CHECK-NEXT:    guard let _resultValue = (unsafe get()) else {
// CHECK-NEXT:      return nil
// CHECK-NEXT:    }
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(_resultValue).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So10singlePick15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&a) @_disfavoredOverload public func singlePick(_ a: inout CInt, _ b: inout CInt) -> Swift::Ref<Swift::MutableCell<CInt>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe singlePick(&a, &b)).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So15constSinglePick15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(borrow a) @_disfavoredOverload public func constSinglePick(_ a: borrowing @_addressable CInt) -> Swift::Ref<Swift::Cell<CInt>>? {
// CHECK-NEXT:    guard let _resultValue = (unsafe constSinglePick(a)) else {
// CHECK-NEXT:      return nil
// CHECK-NEXT:    }
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(_resultValue).assumingMemoryBound(to: Swift::Cell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So10counterPtr15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&c) @_disfavoredOverload public func counterPtr(_ c: inout Counter) -> Swift::Ref<Swift::MutableCell<Counter>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe counterPtr(&c)).assumingMemoryBound(to: Swift::MutableCell<Counter>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So10typedefPtr15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&a) @_disfavoredOverload public func typedefPtr(_ a: inout CInt) -> Swift::Ref<Swift::MutableCell<CInt>>? {
// CHECK-NEXT:    guard let _resultValue = (unsafe typedefPtr(&a)) else {
// CHECK-NEXT:      return nil
// CHECK-NEXT:    }
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(_resultValue).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So16singleTypedefPtr15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&a) @_disfavoredOverload public func singleTypedefPtr(_ a: inout CInt) -> Swift::Ref<Swift::MutableCell<CInt>>? {
// CHECK-NEXT:    guard let _resultValue = (unsafe singleTypedefPtr(&a)) else {
// CHECK-NEXT:      return nil
// CHECK-NEXT:    }
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(_resultValue).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So17nonnullTypedefPtr15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&a) @_disfavoredOverload public func nonnullTypedefPtr(_ a: inout CInt) -> Swift::Ref<Swift::MutableCell<CInt>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe nonnullTypedefPtr(&a)).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------
// CHECK-LABEL:@__swiftmacro_So10asProperty15_SwiftifyImportfMp_.swift
// CHECK-NEXT:------------------------------
// CHECK-NEXT:/// This is an auto-generated wrapper for safer interop
// CHECK-NEXT:@available(swift, obsoleted: 3, renamed: "getter:Counter.property(self:_:)") @_alwaysEmitIntoClient @inline(always) {{(@available\(.*\) )?}}@_lifetime(&c) @_disfavoredOverload
// CHECK-NEXT:public func asProperty(_ c: inout Counter) -> Swift::Ref<Swift::MutableCell<CInt>> {
// CHECK-NEXT:    return unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(unsafe asProperty(&c)).assumingMemoryBound(to: Swift::MutableCell<CInt>.self), borrowing: ()), copying: ())
// CHECK-NEXT:}
// CHECK-NEXT:------------------------------

//--- Inputs/module.modulemap
module RefReturn {
  header "ref-return.h"
  requires cplusplus
}

//--- Inputs/ref-return.h
#pragma once

#include <ptrcheck.h>

struct Counter {
  int value = 0;
  int &get() [[clang::lifetimebound]] { return value; }
  const int &cget() const [[clang::lifetimebound]] { return value; }
  // No lifetime info: no wrapper.
  int &noLifetime() { return value; }
  // Operators are hidden behind subscripts and operators: no wrapper.
  int &operator[](int) [[clang::lifetimebound]] { return value; }
};

inline int &pick(int &a [[clang::lifetimebound]], int &b) { return a; }
inline const int &constPick(const int &a [[clang::lifetimebound]]) { return a; }
inline Counter &counterRef(Counter &c [[clang::lifetimebound]]) { return c; }

// Reference types behind typedefs.
typedef int &IntRef;
inline IntRef typedefRef(int &a [[clang::lifetimebound]]) { return a; }
struct Container {
  using value_type = int;
  using reference = value_type &;
  using const_reference = const value_type &;
  value_type v = 0;
  reference front() [[clang::lifetimebound]] { return v; }
  const_reference cfront() const [[clang::lifetimebound]] { return v; }
};

// Pointers that are not __single may refer to arrays: no wrapper.
inline int *pointer(int *a [[clang::lifetimebound]]) { return a; }
inline int *__unsafe_indexable unsafeIndexable(int &a [[clang::lifetimebound]]) { return &a; }
inline const char *__null_terminated string(int &a [[clang::lifetimebound]]) { return ""; }

// __single pointers are wrapped like references, in an Optional if nullable.
struct SingleCounter {
  int value = 0;
  int *__single _Nonnull get() [[clang::lifetimebound]] { return &value; }
  const int *__single _Nonnull cget() const [[clang::lifetimebound]] { return &value; }
  int *__single getOrNull(bool b) [[clang::lifetimebound]] { return b ? &value : nullptr; }
  int *__single _Nullable getNullable(bool b) [[clang::lifetimebound]] { return b ? &value : nullptr; }
  int *__single _Null_unspecified getUnspecified() [[clang::lifetimebound]] { return &value; }
  // No lifetime info: no wrapper.
  int *__single noLifetime() { return &value; }
  // Operators are hidden behind subscripts and operators: no wrapper.
  int *__single operator()() [[clang::lifetimebound]] { return &value; }
};

inline int *__single _Nonnull singlePick(int &a [[clang::lifetimebound]], int &b) { return &a; }
inline const int *__single constSinglePick(const int &a [[clang::lifetimebound]]) { return &a; }
inline Counter *__single _Nonnull counterPtr(Counter &c [[clang::lifetimebound]]) { return &c; }

template <class T>
struct Holder {
  T value;
  T *__single get() [[clang::lifetimebound]] { return &value; }
};
using IntHolder = Holder<int>;

// __single pointer types behind typedefs.
typedef int *IntPtr;
inline IntPtr __single typedefPtr(int &a [[clang::lifetimebound]]) { return &a; }
typedef int *__single SingleIntPtr;
inline SingleIntPtr singleTypedefPtr(int &a [[clang::lifetimebound]]) { return &a; }
typedef int *_Nonnull NonnullIntPtr;
inline NonnullIntPtr __single nonnullTypedefPtr(int &a [[clang::lifetimebound]]) { return &a; }

// __single pointers that are not imported as Unsafe[Mutable]Pointer<T>: no wrapper.
inline void *__single voidPtr(int &a [[clang::lifetimebound]]) { return &a; }

// Imported as a property accessor: no wrapper.
inline int &asProperty(Counter &c [[clang::lifetimebound]])
    __attribute__((swift_name("getter:Counter.property(self:)"))) {
  return c.value;
}

//--- test.swift
import RefReturn

@available(SwiftStdlib 6.2, *)
func test(_ c: inout Counter, _ x: inout CInt, _ y: inout CInt, _ k: inout Container,
          _ sc: inout SingleCounter, _ h: inout IntHolder) {
#if !NO_CELLS
  do {
    let r: Ref<MutableCell<CInt>> = pick(&x, &y)
    r.value.value = 3
  }
  do {
    let r: Ref<Cell<CInt>> = constPick(x)
    _ = r.value.value
  }
  do {
    let r: Ref<MutableCell<CInt>> = c.get()
    r.value.value += 1
  }
  do {
    let r: Ref<Cell<CInt>> = c.cget()
    _ = r.value.value
  }
  do {
    let r: Ref<MutableCell<Counter>> = counterRef(&c)
    _ = r.value.value.value
  }
  do {
    let r: Ref<MutableCell<CInt>> = typedefRef(&x)
    r.value.value = 4
  }
  do {
    let r: Ref<MutableCell<CInt>> = k.front()
    r.value.value = 5
  }
  do {
    let r: Ref<Cell<CInt>> = k.cfront()
    _ = r.value.value
  }
  do {
    let r: Ref<MutableCell<CInt>> = sc.get()
    r.value.value += 1
  }
  do {
    let r: Ref<Cell<CInt>> = sc.cget()
    _ = r.value.value
  }
  do {
    let r: Ref<MutableCell<CInt>>? = sc.getOrNull(true)
    r?.value.value = 2
  }
  do {
    let r: Ref<MutableCell<CInt>>? = sc.getNullable(false)
    _ = r?.value.value
  }
  do {
    let r: Ref<MutableCell<CInt>>? = sc.getUnspecified()
    _ = r?.value.value
  }
  do {
    let r: Ref<MutableCell<CInt>>? = h.get()
    _ = r?.value.value
  }
  do {
    let r: Ref<MutableCell<CInt>> = singlePick(&x, &y)
    r.value.value = 3
  }
  do {
    let r: Ref<Cell<CInt>>? = constSinglePick(x)
    _ = r?.value.value
  }
  do {
    let r: Ref<MutableCell<Counter>> = counterPtr(&c)
    _ = r.value.value.value
  }
  do {
    let r: Ref<MutableCell<CInt>>? = typedefPtr(&x)
    r?.value.value = 4
  }
  do {
    let r: Ref<MutableCell<CInt>>? = singleTypedefPtr(&x)
    r?.value.value = 5
  }
  do {
    let r: Ref<MutableCell<CInt>> = nonnullTypedefPtr(&x)
    r.value.value = 6
  }
#endif
  // Unwrapped functions only have the original overload.
  let _: UnsafeMutablePointer<CInt> = unsafe c.noLifetime()
  let _: UnsafeMutablePointer<CInt>! = unsafe pointer(&x)
  let _: UnsafeMutablePointer<CInt>! = unsafe unsafeIndexable(&x)
  let _: UnsafePointer<CChar>! = unsafe string(&x)
  let _: UnsafeMutableRawPointer! = unsafe voidPtr(&x)
  let _: UnsafeMutablePointer<CInt>! = unsafe sc.noLifetime()
  let _: UnsafeMutablePointer<CInt>! = unsafe sc()
  let _: CInt = c[0]
  let _: UnsafeMutablePointer<CInt> = unsafe c.property
  // The originals behind typedefs are still callable.
  let _: IntRef = unsafe typedefRef(&x)
  let _: Container.reference = unsafe k.front()
  let _: IntPtr! = unsafe typedefPtr(&x)
  let _: SingleIntPtr! = unsafe singleTypedefPtr(&x)
  let _: NonnullIntPtr = unsafe nonnullTypedefPtr(&x)
}

#if !NO_CELLS && !SILGEN
// A non-addressable borrowing parameter has no stable address to refer to.
@available(SwiftStdlib 6.2, *)
@_lifetime(borrow x)
func forward(_ x: borrowing CInt) -> Ref<Cell<CInt>> { // expected-note {{it depends on the lifetime of argument 'x'}}
  return constPick(x) // expected-error {{lifetime-dependent value escapes its scope}} expected-note {{this use causes the lifetime-dependent value to escape}}
}
#endif
