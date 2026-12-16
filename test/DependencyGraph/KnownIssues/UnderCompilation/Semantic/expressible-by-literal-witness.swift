// Changing an `ExpressibleByIntegerLiteral` witness in a protocol extension
// changes the direct `function_ref` emitted for cross-module literal callers,
// so `client-Use` must recompile. Today `client-Use` records no edge on the
// protocol extension and skips (rdar://190894514).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Types.swift %t/Ext-before.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Types.swift %t/Ext-after.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure editing `init(integerLiteral:)` witness recompiles literal callers.
// CROSS: {{^}}client-Use: recompile

//--- Types.swift
public protocol MyLit: ExpressibleByIntegerLiteral { init(raw: Int) }
public struct BoxLit: MyLit {
  public var v: Int
  public init(raw: Int) { self.v = raw }
}
//--- Ext-before.swift
extension MyLit {
  public init(integerLiteral value: Int) { self.init(raw: value) }
}
//--- Ext-after.swift
extension MyLit {
  public init(integerLiteral value: Int8) { self.init(raw: Int(value)) }
}
//--- client-Use.swift
import A
public func use() -> BoxLit { 42 }
