// The definition of `Widget`, and the base (`RC`) that declares its
// retain/release, live in an *unreachable* explicit submodule.
// Widget's retain/release operations are methods of that base, which Swift can
// only use through Widget's definition (`RC` is a non-first base, so calling
// them requires adjusting the pointer by an offset that depends on Widget's
// layout).
//
// When the definition is unreachable, `Widget` is imported as unusable.
// Previously, Swift retained `Widget` with an unadjusted `this`, which
// corrupted `Canary::tag`.
//
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
//
// RUN: %target-swift-frontend -typecheck -verify \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   %t%{fs-sep}unreachable.swift -I %t%{fs-sep}Inputs
//
// With a reachable definition, the adjustment is made correctly.
//
// RUN: %target-build-swift %t/reachable.swift -I %t/Inputs -cxx-interoperability-mode=default -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out
//
// REQUIRES: executable_test

//--- Inputs/module.modulemap
module CxxModule {
  header "CxxModule.h"
  export *

  // Full definition of Widget (and of RC, which declares retain/release) lives
  // here. Because this submodule is explicit, the definition is present in the
  // AST but NOT reachable to Swift under a plain `import CxxModule`.
  explicit module Impl {
    header "Impl.h"
    export *
  }
}

//--- Inputs/CxxModule.h
#pragma once

struct Widget;
Widget *getWidget() __attribute__((swift_attr("returns_unretained")));
long long widgetTag(Widget *);      // ground-truth reader: Canary::tag (offset 0)
long long widgetRefCount(Widget *); // ground-truth reader: RC::refCount (offset N)

//--- Inputs/Impl.h
#pragma once

#define SWIFT_SHARED_REFERENCE(_retain, _release)                              \
  __attribute__((swift_attr("import_reference")))                              \
  __attribute__((swift_attr("retain:" #_retain)))                              \
  __attribute__((swift_attr("release:" #_release)))

// Non-empty first base: forces the RC base below to a non-zero offset.
struct Canary {
  long long tag = 0x600DF00D;
};

// Declares the retain/release operations, as a *second* base of Widget, so its
// subobject (and `refCount`) is at a non-zero offset within Widget.
struct RC {
  mutable long long refCount = 1;
  void ref() const { refCount += 1; }
  void deref() const { refCount -= 1; } // N.B. never deletes (instance is static)
};

struct Widget : Canary, RC {
  Widget() = default;
  Widget(const Widget &) = delete;
  Widget &operator=(const Widget &) = delete;
} SWIFT_SHARED_REFERENCE(.ref, .deref);

inline Widget *getWidget() {
  static Widget instance;
  return &instance;
}
inline long long widgetTag(Widget *w) { return w->tag; }
inline long long widgetRefCount(Widget *w) { return w->refCount; }

//--- unreachable.swift
import CxxModule

func test() {
  let w = getWidget() // expected-error {{contains foreign reference type 'Widget', whose definition is not reachable}}
  _ = w
}

//--- reachable.swift
import CxxModule
import CxxModule.Impl

// Force retains that stay alive while we inspect the object.
@inline(never)
func forceRetains<T>(_ t: T) -> (T, T) { return (t, t) }

let w = getWidget()
let held = forceRetains(w)

// A correctly-adjusted retain bumps RC::refCount (at a non-zero offset) and
// leaves Canary::tag alone. An unadjusted call bumps Canary::tag (offset 0)
// instead.
if widgetTag(w) != 0x600DF00D {
  fatalError("retain used an unadjusted `this`: Canary::tag corrupted to " +
             String(widgetTag(w)))
}
print("ok: refCount=\(widgetRefCount(w)) tag=\(widgetTag(w))")

_ = held
