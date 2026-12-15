// Changing a type's generic constraint (`Box<T: P>` to `Box<T: Q>`) alters its
// generic signature. Today the header sits outside `{ ... }` and relies on
// `Node 0`; guards removing `Node 0` arcs to nominals.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Proto.swift %t/before/Box.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Proto.swift %t/after/Box.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Box.swift \
// RUN:   %t/Proto.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Box-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Box.swift \
// RUN:   %t/Proto.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Box-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Proto.swift %t/before/Box.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Box-before.swiftdeps %t/Box-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `Box<T>`'s constraint recompiles a cross-module user.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `Box<T>`'s constraint recompiles an intra-module user.
// INTRA: {{^}}Third: recompile

//--- Proto.swift
public protocol P {}
public protocol Q {}
public struct Both: P, Q { public init() {} }
//--- Third.swift
func third() -> Box<Both> { Box(Both()) }
//--- before/Box.swift
public struct Box<T: P> {
  public var value: T
  public init(_ v: T) { value = v }
}
//--- after/Box.swift
public struct Box<T: Q> {
  public var value: T
  public init(_ v: T) { value = v }
}
//--- client/Use.swift
import A
func use() -> Box<Both> { Box(Both()) }
