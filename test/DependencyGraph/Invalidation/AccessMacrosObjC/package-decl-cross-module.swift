// Editing a `package` function's signature in module A must recompile a
// same-package client in module B. Today only `Node 0` invalidates it; this
// guards against filtering out `package` declarations from module graphs.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -package-name MyPkg \
// RUN:   -o %t/before/A.swiftmodule %t/before/Pkg.swift
// RUN: %emit-module-deps -module-name A -package-name MyPkg \
// RUN:   -o %t/after/A.swiftmodule %t/after/Pkg.swift
// RUN: %compile-deps -module-name B -package-name MyPkg -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure editing `package func pkgHelper()` recompiles a same-package client.
// CROSS: {{^}}client-Use: recompile

//--- before/Pkg.swift
package func pkgHelper() -> Int { 1 }
//--- after/Pkg.swift
package func pkgHelper() -> Int8 { 1 }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout.size(ofValue: pkgHelper()) }
