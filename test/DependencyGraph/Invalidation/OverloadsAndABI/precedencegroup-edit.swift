// Changing a `precedencegroup`'s associativity alters how `10 +++ 5 +++ 2`
// parses. Today `PrecedenceGroupDecl` has no fingerprint and relies on
// `Node 0`; guards removing `Node 0` arcs to precedencegroups.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/OpImpl.swift %t/before/Prec.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/OpImpl.swift %t/after/Prec.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Prec.swift \
// RUN:   %t/OpImpl.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Prec-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Prec.swift \
// RUN:   %t/OpImpl.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Prec-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Use.swift \
// RUN:   %t/OpImpl.swift %t/before/Prec.swift \
// RUN:   -emit-reference-dependencies-path %t/Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Prec-before.swiftdeps %t/Prec-after.swiftdeps \
// RUN:   --users %t/Use.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `CustomPrec` associativity recompiles a client `+++` user.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `CustomPrec` associativity recompiles an intra `+++` user.
// INTRA: {{^}}Use: recompile

//--- OpImpl.swift
public func +++ (lhs: Int, rhs: Int) -> Int { lhs - rhs }
//--- Use.swift
func compute() -> Int { 10 +++ 5 +++ 2 }
//--- before/Prec.swift
precedencegroup CustomPrec { associativity: left }
infix operator +++: CustomPrec
//--- after/Prec.swift
precedencegroup CustomPrec { associativity: right }
infix operator +++: CustomPrec
//--- client/Use.swift
import A
func compute() -> Int { 10 +++ 5 +++ 2 }
