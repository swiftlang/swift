// Members of C++ namespaces are subject to the access level of the import of
// the Clang module that declares them, like top-level C++ declarations.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -typecheck -verify -suppress-notes \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs %t/Internal.swift
// RUN: %target-swift-frontend -typecheck -verify -suppress-notes \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -enable-library-evolution %t/Internal.swift

// RUN: %target-swift-frontend -typecheck -verify -suppress-notes \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -verify-additional-prefix fragile- %t/ImplementationOnly.swift
// RUN: %target-swift-frontend -typecheck -verify -suppress-notes \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -enable-library-evolution %t/ImplementationOnly.swift

// RUN: %target-swift-frontend -typecheck -verify \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -enable-library-evolution %t/Public.swift
// RUN: %target-swift-frontend -typecheck \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -enable-library-evolution -Rmodule-api-import %t/Public.swift 2>&1 \
// RUN:   | %FileCheck %s --check-prefix=REMARK --implicit-check-not=__ObjC

// REMARK: Public.swift:3:28: remark: struct 'Inner' is imported via 'CxxLib'{{$}}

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

public func useTopLevel(_: TopLevel) {}
// expected-error@-1 {{function cannot be declared public because its parameter uses an internal type}}

public func useInner(_: ns.Inner) {}
// expected-error@-1 {{function cannot be declared public because its parameter uses an internal type}}

public struct Wrapper {
  public var inner: ns.Inner
  // expected-error@-1 {{property cannot be declared public because its type uses an internal type}}
}

public func useBoth(_: (ns.Inner, TopLevel)) {}
// expected-error@-1 {{function cannot be declared public because its parameter uses an internal type}}

@inlinable public func inlinable() {
  _ = ns.Inner()
  // expected-error@-1 {{struct 'Inner' is internal and cannot be referenced from an '@inlinable' function}}
  ns.function()
  // expected-error@-1 {{static method 'function()' is internal and cannot be referenced from an '@inlinable' function}}
}

//--- ImplementationOnly.swift
@_implementationOnly import CxxLib // expected-fragile-warning {{safely use '@_implementationOnly' without library evolution}}

public func useInner(_: ns.Inner) {}
// expected-error@-1 {{cannot use struct 'Inner' here; 'CxxLib' has been imported as implementation-only}}

@inlinable public func inlinable() {
  _ = ns.Inner()
  // expected-error@-1 {{struct 'Inner' cannot be used in an '@inlinable' function because 'CxxLib' was imported implementation-only}}
}

//--- Public.swift
public import CxxLib

public func useInner(_: ns.Inner) {}
