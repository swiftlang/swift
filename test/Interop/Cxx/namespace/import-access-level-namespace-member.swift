// Members of C++ namespaces are subject to the access level of the import of
// the Clang module that declares them, like top-level C++ declarations.
// Outside of library-evolution modules, violations are only warnings.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -typecheck -verify -suppress-notes \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -verify-additional-prefix fragile- %t/Internal.swift
// RUN: %target-swift-frontend -typecheck -verify -suppress-notes \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -verify-additional-prefix resilient- -enable-library-evolution \
// RUN:   %t/Internal.swift

// RUN: %target-swift-frontend -typecheck -verify -suppress-notes \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -verify-additional-prefix fragile- %t/ImplementationOnly.swift
// RUN: %target-swift-frontend -typecheck -verify -suppress-notes \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -verify-additional-prefix resilient- -enable-library-evolution \
// RUN:   %t/ImplementationOnly.swift

// RUN: %target-swift-frontend -typecheck -verify \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -enable-library-evolution %t/Public.swift

//--- Inputs/module.modulemap
module CxxLib {
  header "CxxLib.h"
  requires cplusplus
}

//--- Inputs/CxxLib.h
struct TopLevel {};

namespace ns {
  struct Inner {};
  inline void function() {}
}

//--- Internal.swift
internal import CxxLib

public func useTopLevel(_: TopLevel) {} // expected-error {{function cannot be declared public because its parameter uses an internal type}}

public func useInner(_: ns.Inner) {}
// expected-fragile-warning@-1 {{function should not be declared public because its parameter uses an internal}}
// expected-resilient-error@-2 {{function cannot be declared public because its parameter uses an internal type}}

public struct Wrapper {
  public var inner: ns.Inner
  // expected-fragile-warning@-1 {{property should not be declared public because its type uses an internal type}}
  // expected-resilient-error@-2 {{property cannot be declared public because its type uses an internal type}}
}

// The warning applies only when the C++ namespace member is the sole reason
// for the violation.
public func useBoth(_: (ns.Inner, TopLevel)) {} // expected-error {{function cannot be declared public because its parameter uses an internal type}}

@inlinable public func inlinable() {
  _ = ns.Inner()
  // expected-fragile-warning@-1 {{struct 'Inner' is internal and should not be referenced from an '@inlinable' function}}
  // expected-resilient-error@-2 {{struct 'Inner' is internal and cannot be referenced from an '@inlinable' function}}
  ns.function()
  // expected-fragile-warning@-1 {{static method 'function()' is internal and should not be referenced from an '@inlinable' function}}
  // expected-resilient-error@-2 {{static method 'function()' is internal and cannot be referenced from an '@inlinable' function}}
}

//--- ImplementationOnly.swift
@_implementationOnly import CxxLib // expected-fragile-warning {{safely use '@_implementationOnly' without library evolution}}

public func useInner(_: ns.Inner) {}
// expected-fragile-warning@-1 {{cannot use struct 'Inner' here}}
// expected-resilient-error@-2 {{cannot use struct 'Inner' here}}

@inlinable public func inlinable() {
  _ = ns.Inner()
  // expected-fragile-warning@-1 {{struct 'Inner' cannot be used in an '@inlinable' function because}}
  // expected-resilient-error@-2 {{struct 'Inner' cannot be used in an '@inlinable' function because}}
}

//--- Public.swift
public import CxxLib

public func useInner(_: ns.Inner) {}
