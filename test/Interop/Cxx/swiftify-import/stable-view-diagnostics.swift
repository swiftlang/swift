// REQUIRES: std_span
// REQUIRES: swift_feature_SafeInteropWrappers
// REQUIRES: swift_feature_Cells
// REQUIRES: swift_feature_Lifetimes

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Checks which functions get a wrapper by the types the calls are expected to
// return, and the warnings for SWIFT_STABLE_VIEW that has no effect. The exact
// wrappers are checked in stable-view.swift.
// FIXME: enable -eager-macro-checking once imported functions with FRTs inherit FRT availability rdar://175799573
// RUN: %target-swift-frontend -typecheck -plugin-path %swift-plugin-dir -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -enable-experimental-feature Cells -enable-experimental-feature Lifetimes \
// RUN:   -strict-memory-safety -Xcc -Werror %t%{fs-sep}test.swift \
// RUN:   -verify -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}stable-view.h

// The legacy SafeInteropWrappers feature only wraps returned references in
// cells. The diagnostics do not depend on the features.
// RUN: %target-swift-frontend -typecheck -plugin-path %swift-plugin-dir -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -enable-experimental-feature SafeInteropWrappers -enable-experimental-feature Cells -enable-experimental-feature Lifetimes \
// RUN:   -strict-memory-safety -Xcc -Werror %t%{fs-sep}test.swift -D LEGACY \
// RUN:   -verify -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}stable-view.h

// Diagnostics are not emitted while declarations are printed for macro
// expansions, which may import this function first, so it is in its own module.
// RUN: %target-swift-frontend -typecheck -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -strict-memory-safety -Xcc -Werror %t%{fs-sep}accessor.swift \
// RUN:   -verify -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}accessor.h

//--- Inputs/module.modulemap
module StableView {
  header "stable-view.h"
  requires cplusplus
}
module StableViewAccessor {
  header "accessor.h"
  requires cplusplus
}

//--- Inputs/accessor.h
#pragma once

#include <span>
#include <swift/bridging>

struct SWIFT_IMMORTAL_REFERENCE Accessed {
  int data[4] = {1, 2, 3, 4};
};

// expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'getView'; it is imported as a property accessor}}
inline std::span<int> getView(Accessed *a [[clang::lifetimebound]]) SWIFT_STABLE_VIEW SWIFT_NAME(getter:Accessed.view(self:)) { return std::span<int>(a->data, 4); }

//--- accessor.swift
import StableViewAccessor

@available(SwiftStdlib 5.8, *)
func accessor(_ a: Accessed) {
  _ = unsafe a.view
}

//--- Inputs/stable-view.h
#pragma once

#include <span>
#include <swift/bridging>

using IntSpan = std::span<int>;

struct SWIFT_IMMORTAL_REFERENCE RefCounted {
  int data[4] = {1, 2, 3, 4};

  IntSpan view() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return IntSpan(data, 4); }
  int &ref() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data[0]; }
  int *__attribute__((__single__)) single() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data; }

  // The annotation on the out-of-line definition applies to this declaration.
  IntSpan defined() [[clang::lifetimebound]];

  // expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'sized'; it does not return a std::span, a __counted_by pointer, a reference or a __single pointer}}
  void *__attribute__((__sized_by__(4))) sized() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data; }
  // expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'pointer'; it does not return a std::span, a __counted_by pointer, a reference or a __single pointer}}
  int *pointer() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data; }
  // A __single pointer that is not imported as an Unsafe[Mutable]Pointer<T> is not wrapped.
  // expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'voidSingle'; it does not return a std::span, a __counted_by pointer, a reference or a __single pointer}}
  void *__attribute__((__single__)) voidSingle() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data; }
  // expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'selfSingle'; it does not return a std::span, a __counted_by pointer, a reference or a __single pointer}}
  RefCounted *__attribute__((__single__)) selfSingle() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return this; }
  // expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'operator[]'; it is an overloaded operator}}
  int &operator[](int i) [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data[i]; }
};

inline IntSpan RefCounted::defined() SWIFT_STABLE_VIEW { return IntSpan(data, 4); }

inline IntSpan viewOf(RefCounted *r [[clang::lifetimebound]]) SWIFT_STABLE_VIEW { return r->view(); }
inline IntSpan viewOfRef(RefCounted &r [[clang::lifetimebound]]) SWIFT_STABLE_VIEW { return r.view(); }

// The callee can point a reference to a pointer elsewhere, so the result does
// not depend on the instance.
// expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'viewOfPtrRef'; its result does not depend on a pointer or reference to a foreign reference type through 'lifetimebound'}}
inline IntSpan viewOfPtrRef(RefCounted *&r [[clang::lifetimebound]]) SWIFT_STABLE_VIEW { return r->view(); }

// expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'noLifetimebound'; its result does not depend on a pointer or reference to a foreign reference type through 'lifetimebound'}}
inline IntSpan noLifetimebound(RefCounted *r) SWIFT_STABLE_VIEW { return r->view(); }

// Without the annotation, a dependence on a foreign reference type gets no
// wrapper, whether it is passed by pointer or by reference.
inline IntSpan unannotated(RefCounted *r [[clang::lifetimebound]]) { return r->view(); }
inline int &unannotatedRef(RefCounted &r [[clang::lifetimebound]]) { return r.data[0]; }

struct Value {
  int data[4] = {1, 2, 3, 4};
  // expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'view'; its result does not depend on a pointer or reference to a foreign reference type through 'lifetimebound'}}
  IntSpan view() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return IntSpan(data, 4); }
  // expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'Value'; it is a constructor}}
  Value(RefCounted *r [[clang::lifetimebound]]) SWIFT_STABLE_VIEW {}
  Value() {}
  // expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'operator()'; it is an overloaded operator}}
  int *__attribute__((__single__)) operator()() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data; }
};

// Each source needs to be stable.
inline int &mixed(RefCounted *r [[clang::lifetimebound]], Value &v [[clang::lifetimebound]]) SWIFT_STABLE_VIEW { return v.data[0]; }
inline int &mixedPtrRef(RefCounted *r [[clang::lifetimebound]], RefCounted *&rr [[clang::lifetimebound]]) SWIFT_STABLE_VIEW { return r->data[0]; }

// Whether 'this' or a parameter of a class template member is a foreign
// reference type depends on the template arguments, so only a member whose
// sources do not depend on them is diagnosed, once for all instantiations.
template <typename T>
struct Box {
  int data[4] = {1, 2, 3, 4};
  IntSpan viewOf(T *t [[clang::lifetimebound]]) SWIFT_STABLE_VIEW { return t->view(); }
  IntSpan view() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return IntSpan(data, 4); }
  // expected-warning@+1{{SWIFT_STABLE_VIEW has no effect on 'viewOfValue'; its result does not depend on a pointer or reference to a foreign reference type through 'lifetimebound'}}
  IntSpan viewOfValue(Value *v [[clang::lifetimebound]]) SWIFT_STABLE_VIEW { return v->view(); }
};
using RefBox = Box<RefCounted>;
using ValueBox = Box<Value>;

// expected-warning@+2{{SWIFT_STABLE_VIEW is ignored; it can only be applied to a C or C++ function}}
// expected-warning@+1{{SWIFT_STABLE_VIEW is ignored; it can only be applied to a C or C++ function}}
struct SWIFT_STABLE_VIEW Misplaced { int field SWIFT_STABLE_VIEW; };

// expected-warning@+1{{SWIFT_STABLE_VIEW is ignored; it can only be applied to a C or C++ function}}
typedef int MisplacedTypedef SWIFT_STABLE_VIEW;

// expected-warning@+1{{SWIFT_STABLE_VIEW is ignored; it can only be applied to a C or C++ function}}
inline void param(int x SWIFT_STABLE_VIEW) {}

// expected-warning@+1{{SWIFT_STABLE_VIEW is ignored; it can only be applied to a C or C++ function}}
inline void paramType(int *SWIFT_STABLE_VIEW x) {}

//--- test.swift
import StableView

// Macros on imported functions are only expanded when the functions are looked
// up, so each configuration uses all of them.
@available(SwiftStdlib 5.8, *)
func unwrapped(_ r: RefCounted, _ m: Misplaced, _ b: inout RefBox, _ vb: inout ValueBox) {
  var p: RefCounted? = r
  _ = unsafe b.viewOfValue(nil)
  _ = unsafe vb.viewOfValue(nil)
  let _: UnsafeMutableRawPointer! = unsafe r.sized()
  let _: UnsafeMutablePointer<CInt>! = unsafe r.pointer()
  let _: UnsafeMutableRawPointer! = unsafe r.voidSingle()
  let _: RefCounted! = r.selfSingle()
  _ = r[0]
  let _: IntSpan = unsafe viewOfPtrRef(&p)
  let _: IntSpan = unsafe noLifetimebound(r)
  let _: IntSpan = unsafe unannotated(r)
  let _: UnsafeMutablePointer<CInt> = unsafe unannotatedRef(r)
  let _: UnsafeMutablePointer<CInt> = unsafe mixedPtrRef(r, &p)
  let _ = unsafe Value(r)
  let _: MisplacedTypedef = m.field
  param(0)
  paramType(nil)
}

#if LEGACY
@available(SwiftStdlib 5.8, *)
func test(_ r: RefCounted, _ v: inout Value, _ b: inout RefBox, _ vb: inout ValueBox) {
  let _: IntSpan = unsafe r.view()
  let _: IntSpan = unsafe r.defined()
  let _: IntSpan = unsafe viewOf(r)
  let _: IntSpan = unsafe viewOfRef(r)
  let _: IntSpan = unsafe b.viewOf(r)
  let _: MutableSpan<CInt> = v.view()
  let _: MutableSpan<CInt> = vb.view()
}
#else
@available(SwiftStdlib 5.8, *)
func test(_ r: RefCounted, _ v: inout Value, _ b: inout RefBox, _ vb: inout ValueBox) {
  let _: Span<MutableCell<CInt>> = r.view()
  let _: Span<MutableCell<CInt>> = r.defined()
  let _: Span<MutableCell<CInt>> = viewOf(r)
  let _: Span<MutableCell<CInt>> = viewOfRef(r)
  let _: Span<MutableCell<CInt>> = b.viewOf(r)
  let _: Span<MutableCell<CInt>> = v.view()
  let _: Span<MutableCell<CInt>> = vb.view()
}
#endif

@available(SwiftStdlib 6.2, *)
func ref(_ r: RefCounted, _ v: inout Value) {
  let _: Ref<MutableCell<CInt>> = r.ref()
  let _: Ref<MutableCell<CInt>>? = r.single()
  let _: Ref<MutableCell<CInt>> = mixed(r, &v)
  let _: UnsafeMutablePointer<CInt>! = unsafe v()
}
