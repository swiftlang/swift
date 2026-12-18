// Inside a module, changing an `@objc` method called via `AnyObject`
// (`dynamicLookup`) recompiles callers without needing `Node 0`: `AnyObject`
// lookup evaluates `Host`'s conformances (`LookupConformanceRequest`) and
// records `nominal(Host)`, whose body fingerprint changes.
// Contrast with
// KnownIssues/UnderCompilation/Semantic/dynamic-lookup-cross-module.swift.
// REQUIRES: objc_interop

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %compile-deps -module-name A -primary-file %t/before/ObjCClass.swift \
// RUN:   %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/ObjCClass-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/ObjCClass.swift \
// RUN:   %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/ObjCClass-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Use.swift \
// RUN:   %t/before/ObjCClass.swift \
// RUN:   -emit-reference-dependencies-path %t/Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/ObjCClass-before.swiftdeps %t/ObjCClass-after.swiftdeps \
// RUN:   --users %t/Use.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure editing `Host.dynVal()` recompiles `Use` via `nominal(1A4HostC)`.
// INTRA: {{^}}Use: recompile ({{.*}}nominal(1A4HostC){{.*}})

//--- before/ObjCClass.swift
import Foundation
@objc public class Host: NSObject { @objc public func dynVal() -> Int { 1 } }
//--- after/ObjCClass.swift
import Foundation
@objc public class Host: NSObject { @objc public func dynVal() -> Int8 { 1 } }
//--- Use.swift
import Foundation
func callDyn(_ x: AnyObject) -> Int? { x.dynVal?() }
