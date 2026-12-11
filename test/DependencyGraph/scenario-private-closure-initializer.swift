// Editing the closure that initializes a private global with an explicit type
// must not recompile any other file, in this module or in a client module.
// Nothing outside the file can name the global, and its type doesn't depend on
// the initializer. Today the parser hashes the closure's tokens into the file's
// interface hash, so the source-file node changes and every user of `useFlag()`
// recompiles. The embedded module dependency graph is then the only difference
// between the two `A.swiftmodule`s. This is the Photos cascade.
// rdar://183343273.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Module A before and after the edit, built like swift-driver's separate
// -emit-module job builds it. A.swiftmodule embeds the module dependency graph.
// The client files are compiled against the old module.
// RUN: %empty-directory(%t/before-module)
// RUN: %empty-directory(%t/after-module)
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/before-module/A.swiftmodule %t/UsesFlag.swift \
// RUN:   %t/before/Defaults.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/after-module/A.swiftmodule %t/UsesFlag.swift \
// RUN:   %t/after/Defaults.swift
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/Defaults.swift %t/UsesFlag.swift \
// RUN:   -emit-reference-dependencies-path %t/Defaults-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/Defaults.swift %t/UsesFlag.swift \
// RUN:   -emit-reference-dependencies-path %t/Defaults-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/UsesFlag.swift %t/before/Defaults.swift \
// RUN:   -emit-reference-dependencies-path %t/UsesFlag.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/Defaults-before.swiftdeps %t/Defaults-after.swiftdeps \
// RUN:   --users %t/UsesFlag.swiftdeps | %FileCheck --check-prefix=INTRA %s

// The module outputs must be identical, so that the build system has nothing to
// propagate.
// RUN: cmp %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule

// CROSS: {{^}}client-Use: skip
// INTRA: {{^}}UsesFlag: skip

//--- UsesFlag.swift
func g() -> Bool { useFlag() }
//--- before/Defaults.swift
private let flag: Bool = { return true }()
public func useFlag() -> Bool { flag }
//--- after/Defaults.swift
private let flag: Bool = { return false }()
public func useFlag() -> Bool { flag }
//--- client/Use.swift
import A
func f() -> Bool { useFlag() }
