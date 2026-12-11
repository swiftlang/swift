// A caller that only reads an opaque result (`some P`) reaches the underlying
// type through the opaque type's runtime descriptor. Its code doesn't name the
// underlying type, so it needn't recompile when the underlying type changes.
// Contrast with scenario-opaque-result-forwarding.swift.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-ir -Onone -module-name A \
// RUN:   -parse-as-library -primary-file %t/Third.swift \
// RUN:   %t/Outer.swift %t/Ext.swift \
// RUN:   | %FileCheck --check-prefix=IR --implicit-check-not=Impl1 %s
// RUN: %target-swift-frontend -emit-ir -O -module-name A \
// RUN:   -parse-as-library -primary-file %t/Third.swift \
// RUN:   %t/Outer.swift %t/Ext.swift \
// RUN:   | %FileCheck --check-prefix=IR --implicit-check-not=Impl1 %s

// `$s1A5OuterV8renderedQrvpQO` is the opaque type of `rendered`.
// IR: 8renderedQrvpQO

//--- Outer.swift
public protocol P {}
public struct Impl1: P { public init() {} }
public struct Outer { public init() {} }
//--- Ext.swift
extension Outer { public var rendered: some P { Impl1() } }
//--- Third.swift
func third() -> Int { MemoryLayout.size(ofValue: Outer().rendered) }
