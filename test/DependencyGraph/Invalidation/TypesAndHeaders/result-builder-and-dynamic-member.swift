// Adding `buildFinalResult` to a `@resultBuilder`, or changing a protocol-
// extension `@dynamicMemberLookup` subscript or `callAsFunction` to
// `consuming`, recompiles callers without `Node 0` (via `nominal(MyB)` and
// rotating extension keys `nominal(Proto@fp)`).

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Types.swift %t/Edit-before.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Types.swift %t/Edit-after.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Builder.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Builder.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Dyn.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Dyn.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Call.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Call.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Builder.swiftdeps %t/client-Dyn.swiftdeps \
// RUN:   %t/client-Call.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure adding `buildFinalResult` recompiles `@resultBuilder` clients.
// CROSS: {{^}}client-Builder: recompile
// Ensure `consuming` on `subscript(dynamicMember:)` recompiles clients.
// CROSS: {{^}}client-Dyn: recompile
// Ensure `consuming` on `callAsFunction()` recompiles clients.
// CROSS: {{^}}client-Call: recompile

//--- Types.swift
public struct Box {
  public static func make(@MyB _ f: () -> Int) -> Int { f() }
}
@dynamicMemberLookup
public protocol MyDyn { subscript(dynamicMember name: String) -> Int { get } }
public final class DynHost: MyDyn {}
public protocol MyCall { func callAsFunction() -> Int }
public final class CallHost: MyCall {}
//--- Edit-before.swift
@resultBuilder public struct MyB {
  public static func buildBlock(_ x: Int) -> Int { x }
}
extension MyDyn {
  public subscript(dynamicMember name: String) -> Int { 1 }
}
extension MyCall { public func callAsFunction() -> Int { 1 } }
//--- Edit-after.swift
@resultBuilder public struct MyB {
  public static func buildBlock(_ x: Int) -> Int { x }
  public static func buildFinalResult(_ x: Int) -> Int { x * 2 }
}
extension MyDyn {
  public subscript(dynamicMember name: String) -> Int { consuming get { 1 } }
}
extension MyCall { public consuming func callAsFunction() -> Int { 1 } }
//--- client-Builder.swift
import A
public func use() -> Int { Box.make { 1 } }
//--- client-Dyn.swift
import A
public func use(_ x: DynHost) -> Int { x.anything }
//--- client-Call.swift
import A
public func use(_ x: CallHost) -> Int { x() }
