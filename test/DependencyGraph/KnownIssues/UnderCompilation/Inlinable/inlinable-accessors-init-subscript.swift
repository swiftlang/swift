// Editing the body of an `@inlinable` initializer, `get`/`set` accessor, or
// subscript must each recompile cross-module callers. Each construct lives on
// its own struct so fixing one cannot mask the others (rdar://195094736).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/S-before.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/S-after.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Init.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Init.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Prop.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Prop.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Sub.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Sub.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Init.swiftdeps %t/client-Prop.swiftdeps \
// RUN:     %t/client-Sub.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure editing `@inlinable init` body recompiles `client-Init`.
// CROSS: {{^}}client-Init: recompile
// Ensure editing `@inlinable` `get`/`set` bodies recompiles `client-Prop`.
// CROSS: {{^}}client-Prop: recompile
// Ensure editing `@inlinable subscript` body recompiles `client-Sub`.
// CROSS: {{^}}client-Sub: recompile

//--- S-before.swift
public struct SInit {
  public var raw: Int
  @inlinable public init() { self.raw = 1 }
}
public struct SProp {
  public var raw: Int = 0
  public var prop: Int {
    @inlinable get { raw + 1 }
    @inlinable set { raw = newValue + 1 }
  }
}
public struct SSub {
  @inlinable public subscript(_ i: Int) -> Int { i + 1 }
}
//--- S-after.swift
public struct SInit {
  public var raw: Int
  @inlinable public init() { self.raw = 2 }
}
public struct SProp {
  public var raw: Int = 0
  public var prop: Int {
    @inlinable get { raw + 2 }
    @inlinable set { raw = newValue + 2 }
  }
}
public struct SSub {
  @inlinable public subscript(_ i: Int) -> Int { i + 2 }
}
//--- client-Init.swift
import A
public func use() -> Int { SInit().raw }
//--- client-Prop.swift
import A
public func use(_ s: inout SProp) -> Int { s.prop = 5; return s.prop }
//--- client-Sub.swift
import A
public func use(_ s: SSub) -> Int { s[0] }
