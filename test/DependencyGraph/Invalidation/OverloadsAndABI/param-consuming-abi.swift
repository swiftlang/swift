// Changing a parameter from `borrowing` to `consuming` alters its ABI
// (`@guaranteed` to `@owned`). Today only `Node 0` invalidates callers; guards
// removing `Node 0` arcs to top-level functions.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Types.swift %t/before/Take.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Types.swift %t/after/Take.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Take.swift \
// RUN:   %t/Types.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Take-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Take.swift \
// RUN:   %t/Types.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Take-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Types.swift %t/before/Take.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Take-before.swiftdeps %t/Take-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure making `take`'s parameter `consuming` recompiles a client caller.
// CROSS: {{^}}client-Use: recompile
// Ensure making `take`'s parameter `consuming` recompiles an intra caller.
// INTRA: {{^}}Third: recompile

//--- Types.swift
public final class Token {}
//--- Third.swift
func third(_ t: Token) { take(t) }
//--- before/Take.swift
public func take(_ t: borrowing Token) {}
//--- after/Take.swift
public func take(_ t: consuming Token) {}
//--- client/Use.swift
import A
func use(_ t: Token) { take(t) }
