// Changing a type nested in an extension from an enum to a struct must
// recompile its users. The extension's key embeds its body fingerprint, and the
// nested type's key embeds its kind, so the edit replaces both nodes. This
// doesn't depend on the source-file node, or on the fingerprint of `Outer`
// itself.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Module A before and after the edit, built like swift-driver's separate
// -emit-module job builds it. A.swiftmodule embeds the module dependency graph.
// The client files are compiled against the old module.
// RUN: %empty-directory(%t/before-module)
// RUN: %empty-directory(%t/after-module)
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/before-module/A.swiftmodule %t/Outer.swift %t/Third.swift \
// RUN:   %t/before/Bg.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/after-module/A.swiftmodule %t/Outer.swift %t/Third.swift \
// RUN:   %t/after/Bg.swift
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/Bg.swift %t/Outer.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Bg-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/Bg.swift %t/Outer.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Bg-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Third.swift %t/Outer.swift %t/before/Bg.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/Bg-before.swiftdeps %t/Bg-after.swiftdeps --users \
// RUN:   %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// CROSS: {{^}}client-Use: recompile
// INTRA: {{^}}Third: recompile

//--- Outer.swift
public struct Outer { public init() {} }
//--- Third.swift
func third() -> Int { MemoryLayout<Outer.Background>.size }
//--- before/Bg.swift
extension Outer { public enum Background { case color(Int) } }
//--- after/Bg.swift
extension Outer { public struct Background { public var color: Int } }
//--- client/Use.swift
import A
func f() -> Int { MemoryLayout<Outer.Background>.size }
