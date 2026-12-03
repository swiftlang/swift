// RUN: %target-typecheck-verify-swift -I %S/Inputs -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -verify-additional-prefix default- \
// RUN:   -verify-additional-file %S/Inputs%{fs-sep}unsafe-projections.h \
// RUN:   -verify-additional-file %S/Inputs%{fs-sep}always-unsafe-projections.h

// REQUIRES: swift_feature_Lifetimes


import UnsafeProjections
import AlwaysUnsafeProjections

func useProjections(_ sc: SelfContained) {
  // An unsafe projection under its original name must be acknowledged.
  _ = sc.view() // expected-error {{expression uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method 'view()'}}

  _ = unsafe sc.view()

  _ = sc.pointer() // expected-error {{expression uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method 'pointer()'}}

  _ = unsafe sc.pointer()

  // Safe methods need no acknowledgement.
  _ = sc.value()
  _ = sc.selfContained()
}

func useMigrationStub(_ sc: SelfContained) {
  // The renamed spelling still works, and points at the original name.
  _ = unsafe sc.__viewUnsafe()
  // expected-warning@-1 {{'__viewUnsafe()' is deprecated: renamed to 'view()'}}
  // expected-note@-2 {{use 'view()' instead}}

  // The stub's name already says 'Unsafe', so it is only '@unsafe', not
  // '@unsafe(always)': existing code that calls it without acknowledgement
  // keeps compiling (unless strict memory safety is enabled).
  _ = sc.__viewUnsafe()
  // expected-warning@-1 {{'__viewUnsafe()' is deprecated: renamed to 'view()'}}
  // expected-note@-2 {{use 'view()' instead}}
}

// Inherited members are cloned into the derived type; both the original name
// and its stub have to come along.
func useInherited(_ d: InheritedDerived) {
  _ = unsafe d.view()
  _ = unsafe d.pointer()
  _ = d.value()

  _ = unsafe d.__viewUnsafe()
  // expected-warning@-1 {{'__viewUnsafe()' is deprecated: renamed to 'view()'}}
  // expected-note@-2 {{use 'view()' instead}}

  _ = d.view() // expected-error {{expression uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method 'view()'}}
}

// 'value', 'insert' and 'append' used to be carved out of the rename for the
// C++ standard library, whose overlay provides same-named safe wrappers; the
// unsafe import is '@_disfavoredOverload' instead. A user type gets the original
// name plus a stub like any other projection.
func useNotStd(_ n: inout NotStd) {
  _ = unsafe n.value()
  _ = unsafe n.insert(1)
  _ = unsafe n.append(1)

  _ = unsafe n.__valueUnsafe()
  // expected-warning@-1 {{'__valueUnsafe()' is deprecated: renamed to 'value()'}}
  // expected-note@-2 {{use 'value()' instead}}

  _ = unsafe n.__insertUnsafe(1)
  // expected-warning@-1 {{'__insertUnsafe' is deprecated: renamed to 'insert(_:)'}}
  // expected-note@-2 {{use 'insert(_:)' instead}}
}

func useTemplates(_ t: inout TemplateProjections) {
  // The original names are '@unsafe(always)', like those of other methods.
  _ = t.projection(CInt(0)) // expected-error {{expression uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method 'projection'}}
  _ = t.metatype(T: CInt.self) // expected-error {{expression uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method 'metatype(T:)'}}

  // The migration stubs, which share their specialization, are only '@unsafe'.
  _ = t.__projectionUnsafe(CInt(0)) // expected-warning {{'__projectionUnsafe' is deprecated: renamed to 'projection(_:)'}}
  // expected-note@-1 {{use 'projection(_:)' instead}}
  _ = t.__metatypeUnsafe(T: CInt.self) // expected-warning {{'__metatypeUnsafe(T:)' is deprecated: renamed to 'metatype(T:)'}}
  // expected-note@-1 {{use 'metatype(T:)' instead}}
}

func useTemplateAndSafe(_ o: TemplateAndSafeOwner,
                        _ p: UnsafeMutablePointer<CInt>) {
  // Instantiating with a pointer doesn't make this a projection.
  _ = o.identity(p)

  _ = o.vouchedProjection()

  // 'safe' doesn't exempt begin and end, which keep their stubs.
  _ = o.begin() // expected-error {{expression uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method 'begin()'}}
  _ = unsafe o.begin()
  _ = unsafe o.__beginUnsafe() // expected-warning {{'__beginUnsafe()' is deprecated: renamed to 'begin()'}} expected-note {{use 'begin()' instead}}
  _ = unsafe o.__endUnsafe() // expected-warning {{'__endUnsafe()' is deprecated: renamed to 'end()'}} expected-note {{use 'end()' instead}}
}

func useCustomNamed(_ c: inout CustomNamed) {
  // Kept its name because of a custom Swift name, not because the feature let
  // it; like without the feature, it is only '@unsafe'.
  _ = c.get()
}

func useNonEscapableViews(_ o: NonEscapableViewOwner,
                          _ d: NonEscapableViewOwnerDerived) {
  // The view borrows 'o', and Swift enforces that.
  _ = o.view()
  _ = d.view()
  _ = o.__viewUnsafe() // expected-warning {{'__viewUnsafe()' is deprecated: renamed to 'view()'}}
  // expected-note@-1 {{use 'view()' instead}}

  // Swift would have to infer what the view depends on.
  _ = o.unboundView() // expected-error {{expression uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method 'unboundView()'}}
  _ = d.unboundView() // expected-error {{expression uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method 'unboundView()'}}
  _ = unsafe o.unboundView()
  _ = o.__unboundViewUnsafe() // expected-warning {{'__unboundViewUnsafe()' is deprecated: renamed to 'unboundView()'}}
  // expected-note@-1 {{use 'unboundView()' instead}}
}
