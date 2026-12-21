// Changing an `@objc` method called through `AnyObject` (`dynamicLookup`) must
// recompile cross-module callers. Today `ModuleDepGraphFactory` emits no
// `dynamicLookup` nodes and editing inside `Host`'s body leaves `Node 0`
// unchanged, so `client-Use` skips (rdar://195095498).
// Contrast with Invalidation/AccessMacrosObjC/dynamic-lookup-intra.swift.
// REQUIRES: objc_interop
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/before/ObjCClass.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/after/ObjCClass.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure editing `Host.dynVal()` recompiles a cross-module `AnyObject` user.
// CROSS: {{^}}client-Use: recompile

//--- before/ObjCClass.swift
import Foundation
@objc public class Host: NSObject { @objc public func dynVal() -> Int { 1 } }
//--- after/ObjCClass.swift
import Foundation
@objc public class Host: NSObject { @objc public func dynVal() -> Int8 { 1 } }
//--- client/Use.swift
import Foundation
import A
func callDyn(_ x: AnyObject) -> Int? { x.dynVal?() }
