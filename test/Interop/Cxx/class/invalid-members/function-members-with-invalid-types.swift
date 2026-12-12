// RUN: %empty-directory(%t)
// RUN: split-file %s %t
//
// Validate usability of function.h in C++ with clang
// RUN: %target-clang -c -o /dev/null -Xclang -verify -I %t/Inputs %t/ok.cpp
// RUN: %target-clang -c -o /dev/null -Xclang -verify=cxx -I %t/Inputs %t/err.cpp
//
// Compare usability of function.h in Swift with swift-frontend
// RUN: %target-swift-frontend -typecheck -verify -cxx-interoperability-mode=default \
// RUN:   -I %t%{fs-sep}Inputs -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}function.h \
// RUN:   -typo-correction-limit 0 \
// RUN:   %t%{fs-sep}ok.swift -verify-additional-prefix ok-swift-
// RUN: %target-swift-frontend -typecheck -verify -cxx-interoperability-mode=default \
// RUN:   -I %t%{fs-sep}Inputs -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}function.h \
// RUN:   -typo-correction-limit 0 \
// RUN:   %t%{fs-sep}err.swift -verify-additional-prefix swift-
//
// Constructors are defined only when emitting code that calls them
// RUN: %target-swift-frontend -emit-ir -o /dev/null -verify -cxx-interoperability-mode=default \
// RUN:   -I %t%{fs-sep}Inputs -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}function.h \
// RUN:   %t%{fs-sep}irgen.swift -verify-additional-prefix irgen-
//
// Note that we need -typo-correction-limit 0 because otherwise the compiler
// will try to import other members anyway to suggest "did you mean" diagnostics
// that unintentionally trigger even more instantiations and thus errors.
//
// Check module interface of function.h
// RUN: %target-swift-ide-test -print-module -source-filename=x \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -module-to-print=Function | %FileCheck %s

// FIXME: clang now diagnoses BadInit<Ken> and BadInheritor<Ken> in ok.cpp
// REQUIRES: badInitAndBadInheritorFix

//--- Inputs/module.modulemap
module Function {
  header "function.h"
  requires cplusplus
}

//--- Inputs/function.h
#pragma once

// NOTE: Bro<Ken> is an invalid type and will produce an error when instantiated

template <typename K>
struct Bro {
  typename K::enough iAm; // cxx-error {{no type named 'enough'}}
                          // expected-swift-error@-1 {{no type named 'enough'}}
};

// NOTE: like Bro, but only used as a parameter type, so that the instantiation
// is requested while importing a parameter rather than a return type.
template <typename K>
struct Sis {
  typename K::enough iAm; // cxx-error {{no type named 'enough'}}
                          // expected-swift-error@-1 {{no type named 'enough'}}
};

struct Ken {};

// NOTE: BadInit<Ken>'s default member initializer is invalid, but is only
// instantiated when its default constructor is defined.
template <typename K>
struct BadInit {       // expected-irgen-error {{failed to define constructor of 'BadInit<Ken>'}}
                       // expected-irgen-note@-1 {{requested here}}
                       // expected-irgen-note@-2 {{needed here}}
  int iAm = K::enough; // expected-irgen-error {{no member named 'enough'}}
};
using BadInitKen = BadInit<Ken>;

struct __attribute__((swift_attr("import_reference")))
       __attribute__((swift_attr("retain:immortal")))
       __attribute__((swift_attr("release:immortal"))) FRT {};

// NOTE: like BadInit, but a foreign reference type, so its default constructor
// is defined when synthesizing the static factory that serves as its init().
template <typename K>
struct __attribute__((swift_attr("import_reference")))
       __attribute__((swift_attr("retain:immortal")))
       __attribute__((swift_attr("release:immortal")))
BadInitRef {           // expected-swift-note {{requested here}}
                       // expected-swift-note@-1 {{needed here}}
  int iAm = K::enough; // expected-swift-error {{no member named 'enough'}}
};
using BadInitRefKen = BadInitRef<Ken>;

struct IntCtorBase {
  IntCtorBase(int) {}
};

// NOTE: like BadInit, but its default member initializer is only instantiated
// when its inherited constructor is defined.
template <typename K>
struct BadInheritor : IntCtorBase {
  using IntCtorBase::IntCtorBase; // expected-irgen-error {{failed to define constructor of 'BadInheritor<Ken>'}}
                                  // expected-irgen-note@-1 {{requested here}}
                                  // expected-irgen-note@-2 {{needed here}}
  int iAm = K::enough; // expected-irgen-error {{no member named 'enough'}}
};
using BadInheritorKen = BadInheritor<Ken>;

// None of GoodStruct's members should prevent it from being imported sans error
struct GoodStruct {
  GoodStruct() = default;

  // FIXME: constructors are imported eagerly, so having this member would make GoodStruct unusable
  // GoodStruct(Bro<Ken>, Bro<Ken>);
  // NOTE: if the above has only one argument, Bro<Ken> will get instantiated
  // while considering the copy constructor overload candidate.

  // expected-swift-note@+3 {{explicitly marked unavailable here}}
  // expected-swift-note@+2 {{explicitly marked unavailable here}}
  // expected-swift-note@+1 {{explicitly marked unavailable here}}
  Bro<Ken> badReturn() const;
  // expected-swift-note@-1 {{requested here}}

  // expected-swift-note@+2 {{unavailable (cannot import)}}
  // expected-swift-note@+1 {{unavailable (cannot import)}}
  void badArg(Bro<Ken>) const;

  // Sis<Ken> is only ever named as a parameter type, so its instantiation is
  // requested while importing a parameter rather than a return type.
  void badParam(
    Sis<Ken> // expected-swift-note {{requested here}}
  ) const;

  // Define this valid overload so that badParam(Sis<Ken>) so that we have
  // something to legitimately look up.
  void badParam(int ok) const;

  // expected-swift-note@+1 * {{explicitly marked unavailable here}}
  Bro<Ken> getBad() const;

  // expected-swift-note@+2 {{unavailable (cannot import)}}
  // expected-swift-note@+1 {{unavailable (cannot import)}}
  static Bro<Ken> badStatic(Bro<Ken>);

  // expected-swift-note@+1 * {{unavailable (cannot import)}}
  virtual Bro<Ken> badVirtual(Bro<Ken>);

  void overloadsSameNumArgs(int) const;
  void overloadsSameNumArgs(Bro<Ken>) const;

  // expected-swift-note@+1 {{declared here}}
  void overloadsDiffNumArgs(int, int) const;
  void overloadsDiffNumArgs(Bro<Ken>) const;

  // FIXME: operators are imported eagerly, so having this member would make GoodStruct unusable
  // int operator+(Bro<Ken>) const;

  // FIXME: begin()/end() are imported eagerly to derive the CxxSequence
  // conformance, so having these members would make GoodStruct unusable
  // Bro<Ken> begin() const;
  // Bro<Ken> end() const;

  // Return type templates are instantiated only if the function member is
  // actually imported, e.g., not if the function member is deleted.
  Bro<Ken> operator~() const = delete;
  Bro<Ken> deleted() const = delete;
  Bro<Ken> frtArgByValue(FRT) const; // expected-ok-swift-note {{takes foreign reference type 'FRT' by value}}
};
// CHECK:      struct GoodStruct {
// CHECK-NEXT:   init()
//
// CHECK-NEXT:   @available(*, unavailable, message: "return type is unavailable in Swift")
// CHECK-NEXT:   func badReturn() -> Never
//
// NOTE-MISSING: func badArg(_: Never)
//
// CHECK-NEXT:   func badParam(_ ok: CInt)
// NOTE-MISSING: func badParam(_: Never)
//
// CHECK-NEXT:   @available(*, unavailable, message: "return type is unavailable in Swift")
// CHECK-NEXT:   func getBad() -> Never
//
// NOTE-MISSING: func badStatic(_: Never) -> Never
//
// NOTE-MISSING: func badVirtual(_: Never) -> Never
//
// CHECK-NEXT:   func overloadsSameNumArgs(_: CInt)
// NOTE-MISSING: func overloadsSameNumArgs(_: Never)
//
// CHECK-NEXT:   func overloadsDiffNumArgs(_: CInt, _: CInt)
// NOTE-MISSING: func overloadsDiffNumArgs(_: Never)
// CHECK-NEXT: }


struct DerivedGoodStruct : GoodStruct {};
// CHECK:      struct DerivedGoodStruct {
// CHECK-NEXT:   init()
// CHECK-NEXT:   func badReturn() -> Never
// CHECK-NEXT:   func badParam(_ ok: CInt)
// CHECK-NEXT:   func getBad() -> Never
// NOTE-MISSING: func badVirtual(_: Never) -> Never
// CHECK-NEXT:   func overloadsSameNumArgs(_ __param0: CInt)
// CHECK-NEXT:   func overloadsDiffNumArgs(_ __param0: CInt, _ __param1: CInt)
// CHECK-NEXT: }

struct UsingGoodStruct : GoodStruct {
  using GoodStruct::badReturn;
  using GoodStruct::badArg;
  using GoodStruct::getBad;
  using GoodStruct::badStatic;
};

// CHECK:      struct UsingGoodStruct {
// CHECK-NEXT:   init()
// CHECK-NEXT:   func badReturn() -> Never
// CHECK-NEXT:   func badParam(_ ok: CInt)
// CHECK-NEXT:   func getBad() -> Never
// CHECK-NEXT:   func overloadsSameNumArgs(_ __param0: CInt)
// CHECK-NEXT:   func overloadsDiffNumArgs(_ __param0: CInt, _ __param1: CInt)
// CHECK-NEXT: }


struct UsesGoodStruct {
  GoodStruct field;
  GoodStruct returns() const;
  void takes(GoodStruct) const;
};
// CHECK:      struct UsesGoodStruct {
// CHECK-NEXT:   init(field: GoodStruct)
// CHECK-NEXT:   init()
// CHECK-NEXT:   var field: GoodStruct
// CHECK-NEXT:   func returns() -> GoodStruct
// CHECK-NEXT:   func takes(_: GoodStruct)
// CHECK-NEXT: }

// Member function templates are imported lazily, so none of these should
// prevent HasTemplateMembers from being imported sans error.
struct HasTemplateMembers {
  template <class T>
  int goodTemplate(T t) const { return 0; }

  // expected-swift-note@+2 {{explicitly marked unavailable here}}
  template <class T>
  Bro<Ken> badTemplate(T t) const;

  // expected-swift-note@+3 {{explicitly marked unavailable here}}
  template <class T>
  __attribute__((swift_name("renamedBadTemplate(_:)")))
  Bro<Ken> badTemplateWithSwiftName(T t) const;

  // expected-swift-note@+2 {{explicitly marked unavailable here}}
  template <class T>
  static Bro<Ken> badStaticTemplate(T t);
};
// CHECK:      struct HasTemplateMembers {
// CHECK-NEXT:   init()
// CHECK-NEXT:   func goodTemplate<T>(_ t: T) -> CInt
// CHECK-NEXT:   @available(*, unavailable, message: "return type is unavailable in Swift")
// CHECK-NEXT:   func badTemplate<T>(_ t: T) -> Never
// CHECK-NEXT:   @available(*, unavailable, message: "return type is unavailable in Swift")
// CHECK-NEXT:   func renamedBadTemplate<T>(_ t: T) -> Never
// CHECK-NEXT:   @available(*, unavailable, message: "return type is unavailable in Swift")
// CHECK-NEXT:   static func badStaticTemplate<T>(_ t: T) -> Never
// CHECK-NEXT: }

// Constructor templates are imported lazily too, so importing this type should
// not instantiate Bro<Ken>.
struct HasBadCtorTemplate {
  template <class T>
  HasBadCtorTemplate(T t, Bro<Ken> b);
};

//--- ok.cpp
// expected-no-diagnostics
#include <function.h>

void ok(void) {
  GoodStruct gs;
  gs.overloadsDiffNumArgs(42, 24);
  DerivedGoodStruct dgs;
  UsingGoodStruct ugs;

  UsesGoodStruct usgs;
  auto f = usgs.field;
  f = usgs.returns();
  usgs.takes(f);

  HasTemplateMembers htm;
  htm.goodTemplate(42);

  // Instantiates BadInit<Ken> but not its default member initializer.
  (void)sizeof(BadInitKen);
  (void)sizeof(BadInitRefKen);
  (void)sizeof(BadInheritorKen);
}

//--- err.cpp
#include <function.h>

void err(void) {
  GoodStruct gs;
  gs.overloadsSameNumArgs(42); // cxx-note {{requested here}}
  // The Bro<Ken> type is instantiated while considering overloads candidates
  // for GoodStruct::overloadsSameNumArgs(_).

  gs.badParam(42); // cxx-note {{requested here}}
  // Likewise, Sis<Ken> is instantiated while considering overload candidates
  // for GoodStruct::badParam(_).

  // It is only instantiated once and thus no longer triggers diagnostics in
  // its following uses:
  auto inc = gs.badReturn();
  gs.badArg(inc);
  auto inc2 = gs.getBad();
  GoodStruct::badStatic(inc2);
  gs.badVirtual(inc);

  DerivedGoodStruct dgs;
  auto dinc = dgs.badReturn();
  dgs.badArg(dinc);
  auto dinc2 = dgs.getBad();
  DerivedGoodStruct::badStatic(dinc2);
  dgs.badVirtual(dinc);

  UsingGoodStruct ugs;
  auto uinc = ugs.badReturn();
  ugs.badArg(uinc);
  auto uinc2 = ugs.getBad();
  UsingGoodStruct::badStatic(uinc2);
}

//--- ok.swift
import Function


func ok() {
  let _: UnsafePointer<GoodStruct>
  let _: UnsafePointer<DerivedGoodStruct>
  let _: UnsafePointer<UsingGoodStruct>
  let _: UnsafePointer<UsesGoodStruct>
  let _: UnsafePointer<HasBadCtorTemplate>

  // Importing BadInitKen should not define its default constructor.
  let _: UnsafePointer<BadInitKen>

  // Nor should type-checking calls to its initializers.
  let _ = BadInitKen()
  let _ = BadInitKen(iAm: 42)

  // Importing BadInitRefKen should not synthesize its static factories.
  let _: BadInitRefKen? = nil

  // Importing BadInheritorKen should not define its inherited constructor.
  let _: UnsafePointer<BadInheritorKen>

  // Nor should type-checking calls to it.
  let _ = BadInheritorKen(42)

  let gs = GoodStruct()
  // TODO: calling overloadsDiffNumArgs(_:_) should work since we should never
  //       need to import the (invalid) single-argument overload. The following
  //       call is commented out so that ok.swift compiles without C++ errors,
  //       but should be added back when this behavior is fixed.
  // gs.overloadsDiffNumArgs(42, 24)

  // NOTE: these function members have invalid return types but aren't imported,
  // so attempting to use them should ONLY trigger missing member diagnostics
  // and no template instantiation errors.
  let _ = ~gs  // expected-error {{cannot be applied}}
  gs.deleted() // expected-error {{has no member}}
  gs.frtArgByValue() // expected-error {{has no member}}

  let _ = DerivedGoodStruct()
  let _ = UsingGoodStruct()

  let usgs = UsesGoodStruct()
  var f = usgs.field
  f = usgs.returns()
  usgs.takes(f)

  // Looking up one member function template must not import the others.
  let htm = HasTemplateMembers()
  let _: CInt = htm.goodTemplate(42 as CInt)
}

//--- err.swift
import Function

func err() {
  let gs = GoodStruct()
  let inc = gs.badReturn()  // expected-swift-error {{is unavailable}}
                            // expected-swift-warning@-1 {{an enum with no cases}}
                            // expected-swift-note@-2 {{add an explicit type annotation}}
  gs.badArg(inc)            // expected-swift-error {{has no member}}

  // Importing this overload set instantiates Sis<Ken> for the other overloads.
  gs.badParam(42)

  let inc2 = gs.getBad()     // expected-swift-error {{is unavailable}}
                             // expected-swift-warning@-1 {{an enum with no cases}}
                             // expected-swift-note@-2 {{add an explicit type annotation}}
  GoodStruct.badStatic(inc2) // expected-swift-error {{has no member}}
  gs.badVirtual(inc)        // expected-swift-error {{has no member}}

  let _ = GoodStruct(inc) // expected-swift-error {{call that takes no arguments}}

  // TODO: overload sets are looked up and imported as a group, so even the
  //       valid overloads of the following methods are missing due to invalid
  //       members in the overload set
  gs.overloadsSameNumArgs(42)
  gs.overloadsSameNumArgs(inc) // expected-swift-error {{cannot convert value of type 'Never'}}

  gs.overloadsDiffNumArgs(42, 24)
  gs.overloadsDiffNumArgs(inc) // expected-swift-error {{cannot convert value of type 'Never'}}
                               // expected-swift-error@-1 {{missing argument for parameter #2 in call}}

  let dgs = DerivedGoodStruct()
  let dinc = dgs.badReturn()  // expected-swift-error {{is unavailable}}
                              // expected-swift-warning@-1 {{an enum with no cases}}
                              // expected-swift-note@-2 {{add an explicit type annotation}}
  dgs.badArg(dinc)            // expected-swift-error {{has no member}}

  let _ = dgs.getBad()  // expected-swift-error {{is unavailable}}

  dgs.badVirtual(dinc)        // expected-swift-error {{has no member}}

  let ugs = UsingGoodStruct()
  let uinc = ugs.badReturn() // expected-swift-error {{is unavailable}}
                             // expected-swift-warning@-1 {{an enum with no cases}}
                             // expected-swift-note@-2 {{add an explicit type annotation}}
  ugs.badArg(uinc)           // expected-swift-error {{has no member}}

  let _ = ugs.getBad()  // expected-swift-error {{is unavailable}}

  // Bro<Ken> has already been instantiated above, so these only diagnose the
  // unavailable return type.
  let htm = HasTemplateMembers()
  _ = htm.badTemplate(42 as CInt)                      // expected-swift-error {{is unavailable}}
  _ = htm.renamedBadTemplate(42 as CInt)               // expected-swift-error {{is unavailable}}
  _ = HasTemplateMembers.badStaticTemplate(42 as CInt) // expected-swift-error {{is unavailable}}

  // Synthesizing BadInitRef<Ken>'s static factory defines its default
  // constructor, which instantiates the bad default member initializer.
  let _ = BadInitRefKen()
}

//--- irgen.swift
import Function

func irgen() {
  // Emitting a call to BadInit<Ken>'s default constructor defines it, which
  // instantiates the bad default member initializer.
  let _ = BadInitKen()

  // Likewise for BadInheritor<Ken>'s inherited constructor.
  let _ = BadInheritorKen(42)
}
