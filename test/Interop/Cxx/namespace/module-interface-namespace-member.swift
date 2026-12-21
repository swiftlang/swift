// A module interface names the Clang module that declares a C++ namespace
// member, even if the interface doesn't import that module.
//
// A namespace declared in several Clang modules may be qualified with a
// different module than its member; such an interface must still verify.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-module -module-name Producer \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -o %t/Producer.swiftmodule %t/Producer.swift
// RUN: %target-swift-frontend -typecheck -module-name Lib \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs -I %t \
// RUN:   -enable-library-evolution -swift-version 5 \
// RUN:   -emit-module-interface-path %t/Lib.swiftinterface %t/Lib.swift
// RUN: %FileCheck %s --input-file %t/Lib.swiftinterface

// Which module qualifies the namespace depends on the order in which the
// Clang modules are loaded, so check both import orders.
// RUN: %target-swift-frontend -typecheck -module-name Split \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -enable-library-evolution -swift-version 5 \
// RUN:   -emit-module-interface-path %t/Split.swiftinterface %t/Split.swift
// RUN: %FileCheck %s --check-prefix=SPLIT-AB --input-file %t/Split.swiftinterface
// RUN: %target-swift-typecheck-module-from-interface(%t/Split.swiftinterface) \
// RUN:   -module-name Split -cxx-interoperability-mode=default -I %t/Inputs

// RUN: %target-swift-frontend -typecheck -module-name Split \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs \
// RUN:   -enable-library-evolution -swift-version 5 -D REVERSED \
// RUN:   -emit-module-interface-path %t/SplitReversed.swiftinterface \
// RUN:   %t/Split.swift
// RUN: %FileCheck %s --check-prefix=SPLIT-BA \
// RUN:   --input-file %t/SplitReversed.swiftinterface
// RUN: %target-swift-typecheck-module-from-interface(%t/SplitReversed.swiftinterface) \
// RUN:   -module-name Split -cxx-interoperability-mode=default -I %t/Inputs

//--- Inputs/module.modulemap
module CxxLib {
  header "CxxLib.h"
  requires cplusplus
}

module SplitA {
  header "SplitA.h"
  requires cplusplus
}

module SplitB {
  header "SplitB.h"
  requires cplusplus
}

//--- Inputs/CxxLib.h
struct TopLevel {};

namespace ns {
  struct Inner {};
}

//--- Producer.swift
public import CxxLib

public func makeTopLevel() -> TopLevel { TopLevel() }
public func makeInner() -> ns.Inner { ns.Inner() }

//--- Lib.swift
public import Producer

// The types of these properties are inferred from Producer, so Lib never
// imports CxxLib itself.
public struct S {
  public var topLevel = makeTopLevel()
  public var inner = makeInner()
}

// CHECK:      public struct S {
// CHECK-NEXT:   public var topLevel: CxxLib::TopLevel
// CHECK-NEXT:   public var inner: CxxLib::ns.CxxLib::Inner
// CHECK-NEXT: }

//--- Inputs/SplitA.h
namespace split {
  struct FromA {};
}

//--- Inputs/SplitB.h
namespace split {
  struct FromB {};
}

//--- Split.swift
#if REVERSED
public import SplitB
public import SplitA
#else
public import SplitA
public import SplitB
#endif

public func useA(_: split.FromA) {}
public func useB(_: split.FromB) {}

// SPLIT-AB: public func useA(_: SplitB::split.SplitA::FromA)
// SPLIT-AB: public func useB(_: SplitB::split.SplitB::FromB)

// SPLIT-BA: public func useA(_: SplitA::split.SplitA::FromA)
// SPLIT-BA: public func useB(_: SplitA::split.SplitB::FromB)

// Implementation detail: currently the namespace is qualified with the module
// imported last. We only care that the interface verifies either way.
