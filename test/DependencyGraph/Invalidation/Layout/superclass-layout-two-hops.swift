// Adding a private stored property to fragile superclass `Base` shifts field
// offsets in subclass `Sub`, so two-hop users of `Sub` must recompile. Unlike
// struct composition, `SuperclassTypeRequest` records `nominal(Base)` directly
// in users of `Sub`, so both recompile without needing `Node 0`.
// Contrast with
// KnownIssues/UnderCompilation/Layout/stored-property-layout-two-hops.swift.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Sub.swift %t/before/Base.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Sub.swift %t/after/Base.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Base.swift \
// RUN:   %t/Sub.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Base-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Base.swift \
// RUN:   %t/Sub.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Base-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Sub.swift %t/before/Base.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Base-before.swiftdeps %t/Base-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure growing `Base` recompiles a cross-module user of subclass `Sub`.
// CROSS: {{^}}client-Use: recompile
// Ensure growing `Base` recompiles an intra-module user of subclass `Sub`.
// INTRA: {{^}}Third: recompile

//--- Sub.swift
public class Sub: Base { public var c = 0 }
//--- Third.swift
func readC(_ s: Sub) -> Int { s.c }
//--- before/Base.swift
public class Base { public var a = 0 }
//--- after/Base.swift
public class Base { public var a = 0; private var b = 0 }
//--- client/Use.swift
import A
func readC(_ s: Sub) -> Int { s.c }
