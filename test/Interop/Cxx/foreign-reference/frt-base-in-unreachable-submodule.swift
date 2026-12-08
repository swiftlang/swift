// The definitions of Widget and Gadget, and of the bases that declare their
// retain/release operations, live in an *unreachable* explicit submodule.
// Those operations take a non-first base, so calling them requires adjusting
// the pointer by an offset that depends on the FRT's layout:
//
//   - Widget's operations are methods of its base RC.
//   - Gadget's operations are free functions taking its base SharedRC *.
//
// When the definition is unreachable, the FRT is imported as unusable.
// Otherwise, Swift would retain an unadjusted pointer and corrupt Canary::tag.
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

  // Full definitions of Widget and Gadget (and of the bases that declare their
  // retain/release) live here. Because this submodule is explicit, the
  // definitions are present in the AST but NOT reachable to Swift under a plain
  // `import CxxModule`.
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

struct SharedRC;
void rcRetain(SharedRC *);
void rcRelease(SharedRC *);

struct Gadget;
Gadget *getGadget() __attribute__((swift_attr("returns_unretained")));
long long gadgetTag(Gadget *);      // ground-truth reader: Canary::tag (offset 0)
long long gadgetRefCount(Gadget *); // ground-truth reader: SharedRC::refCount (offset N)

//--- Inputs/Impl.h
#pragma once

#define SWIFT_SHARED_REFERENCE(_retain, _release)                              \
  __attribute__((swift_attr("import_reference")))                              \
  __attribute__((swift_attr("retain:" #_retain)))                              \
  __attribute__((swift_attr("release:" #_release)))

// Non-empty first base: forces the RC bases below to a non-zero offset.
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

// The *second* base of Gadget. Swift only accepts a free retain/release
// function taking a base if that base is itself an FRT.
struct SharedRC {
  long long refCount = 1;
  SharedRC() = default;
  SharedRC(const SharedRC &) = delete;
  SharedRC &operator=(const SharedRC &) = delete;
} SWIFT_SHARED_REFERENCE(rcRetain, rcRelease);

inline void rcRetain(SharedRC *rc) { rc->refCount += 1; }
inline void rcRelease(SharedRC *rc) { rc->refCount -= 1; } // N.B. never deletes

struct Gadget : Canary, SharedRC {
  Gadget() = default;
  Gadget(const Gadget &) = delete;
  Gadget &operator=(const Gadget &) = delete;
} SWIFT_SHARED_REFERENCE(rcRetain, rcRelease);

inline Gadget *getGadget() {
  static Gadget instance;
  return &instance;
}
inline long long gadgetTag(Gadget *g) { return g->tag; }
inline long long gadgetRefCount(Gadget *g) { return g->refCount; }

//--- unreachable.swift
import CxxModule

func test() {
  let w = getWidget() // expected-error {{contains foreign reference type 'Widget', whose definition is not reachable}}
  _ = w
  let g = getGadget() // expected-error {{contains foreign reference type 'Gadget', whose definition is not reachable}}
  _ = g
}

//--- reachable.swift
import CxxModule
import CxxModule.Impl

// Force retains that stay alive while we inspect the object.
@inline(never)
func forceRetains<T>(_ t: T) -> (T, T) { return (t, t) }

// A correctly-adjusted retain bumps the base's refCount (at a non-zero offset)
// and leaves Canary::tag alone. An unadjusted call bumps Canary::tag
// (offset 0) instead.

let w = getWidget()
let heldWidget = forceRetains(w)
if widgetTag(w) != 0x600DF00D {
  fatalError("Widget retain used an unadjusted `this`: Canary::tag corrupted to " +
             String(widgetTag(w)))
}
print("Widget ok: refCount=\(widgetRefCount(w)) tag=\(widgetTag(w))")

let g = getGadget()
let heldGadget = forceRetains(g)
if gadgetTag(g) != 0x600DF00D {
  fatalError("Gadget retain used an unadjusted pointer: Canary::tag corrupted to " +
             String(gadgetTag(g)))
}
print("Gadget ok: refCount=\(gadgetRefCount(g)) tag=\(gadgetTag(g))")

_ = heldWidget
_ = heldGadget
