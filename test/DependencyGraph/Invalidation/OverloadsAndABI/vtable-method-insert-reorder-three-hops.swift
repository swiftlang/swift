// Inserting an `open func` in `Base` shifts vtable slots for `Mid`, `Leaf`,
// and callers of `Leaf.target()`. Passes without `Node 0` because
// `SuperclassTypeRequest` records `nominal(Base)` transitively in callers.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Base-before.swift %t/Mid.swift %t/Leaf.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Base-after.swift %t/Mid.swift %t/Leaf.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/Base-before.swift \
// RUN:   %t/Mid.swift %t/Leaf.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Base-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Base-after.swift \
// RUN:   %t/Mid.swift %t/Leaf.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Base-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/Base-before.swift %t/Mid.swift %t/Leaf.swift \
// RUN:   -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Base-before.swiftdeps %t/Base-after.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure shifting `Base`'s vtable recompiles cross-module `Leaf` callers.
// CROSS: {{^}}client-Use: recompile
// Ensure shifting `Base`'s vtable recompiles intra-module `Leaf` callers.
// INTRA: {{^}}Caller: recompile

//--- Base-before.swift
open class Base { open func target() -> Int { 1 } }
//--- Base-after.swift
open class Base {
  open func inserted() -> Int { 0 }
  open func target() -> Int { 1 }
}
//--- Mid.swift
open class Mid: Base {}
//--- Leaf.swift
open class Leaf: Mid { open override func target() -> Int { 3 } }
//--- Caller.swift
public func call(_ x: Leaf) -> Int { x.target() }
//--- client-Use.swift
import A
public func use(_ x: Leaf) -> Int { x.target() }
