// `compute(_ x: Int = defVal())` calls an `@inlinable` helper in its default
// argument. Editing `defVal()`'s body must recompile callers that invoke
// `compute()` with the default argument. Today all skip (rdar://195094736).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Helper-before.swift %t/Func.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Helper-after.swift %t/Func.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure editing `defVal()`'s `@inlinable` body recompiles `compute()` callers.
// CROSS: {{^}}client-Use: recompile

//--- Helper-before.swift
@inlinable public func defVal() -> Int { 1 }
//--- Helper-after.swift
@inlinable public func defVal() -> Int { 2 }
//--- Func.swift
public func compute(_ x: Int = defVal()) -> Int { x }
//--- client-Use.swift
import A
public func use() -> Int { compute() }
