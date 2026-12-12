// Adding a conformance in a type's header can change which overload a user of
// the type calls: here `pick(S())` moves from `pick(_: Any)` to `pick<T:
// Hashable>`. So the users must recompile. Today only the source-file node
// invalidates them, because the type's fingerprint covers its body but not its
// header.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Module A before and after the edit, built like swift-driver's separate
// -emit-module job builds it. A.swiftmodule embeds the module dependency graph.
// The client files are compiled against the old module.
// RUN: %empty-directory(%t/before-module)
// RUN: %empty-directory(%t/after-module)
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/before-module/A.swiftmodule %t/Over.swift %t/Third.swift \
// RUN:   %t/before/S.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/after-module/A.swiftmodule %t/Over.swift %t/Third.swift \
// RUN:   %t/after/S.swift
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/S.swift %t/Over.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/S-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/S.swift %t/Over.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/S-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Third.swift %t/Over.swift %t/before/S.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/S-before.swiftdeps %t/S-after.swiftdeps --users \
// RUN:   %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// CROSS: {{^}}client-Use: recompile
// INTRA: {{^}}Third: recompile

//--- Over.swift
public func pick<T: Hashable>(_ t: T) -> Int { 1 }
public func pick(_ a: Any) -> Int { 2 }
//--- Third.swift
func third() -> Int { pick(S()) }
//--- before/S.swift
public struct S { public init() {} }
//--- after/S.swift
public struct S: Hashable { public init() {} }
//--- client/Use.swift
import A
func f() -> Int { pick(S()) }
