// A function's opaque result type is part of its interface, because a client
// lays out the value with the underlying type. A change to the underlying
// type must change the function's fingerprint in both graphs, whether it comes
// from the body, a callee's return type, or a result builder.
// rdar://193673603.
// XFAIL: *

// DEFINE: %{args} = -emit-module -module-name A -parse-as-library \
// DEFINE:   -experimental-skip-non-inlinable-function-bodies-without-types

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend %{args} -o %t/body-before.swiftmodule %t/body-before.swift
// RUN: %target-swift-frontend %{args} -o %t/body-after.swiftmodule %t/body-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/body-before.swiftmodule --output-filename=%t/body-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/body-after.swiftmodule --output-filename=%t/body-after.yaml
// RUN: cat %t/body-after.yaml %t/body-before.yaml | %FileCheck --check-prefix=CHANGED-VALUE -DNAME=make %s
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/body-before.swift -emit-reference-dependencies-path %t/body-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/body-after.swift -emit-reference-dependencies-path %t/body-after.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/body-before.swiftdeps --output-filename=%t/body-file-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/body-after.swiftdeps --output-filename=%t/body-file-after.yaml
// RUN: cat %t/body-file-after.yaml %t/body-file-before.yaml | %FileCheck --check-prefix=CHANGED-VALUE -DNAME=make %s

// RUN: %target-swift-frontend %{args} -o %t/callee-before.swiftmodule %t/callee-before.swift
// RUN: %target-swift-frontend %{args} -o %t/callee-after.swiftmodule %t/callee-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/callee-before.swiftmodule --output-filename=%t/callee-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/callee-after.swiftmodule --output-filename=%t/callee-after.yaml
// RUN: cat %t/callee-after.yaml %t/callee-before.yaml | %FileCheck --check-prefix=CHANGED-VALUE -DNAME=make %s
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/callee-before.swift -emit-reference-dependencies-path %t/callee-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/callee-after.swift -emit-reference-dependencies-path %t/callee-after.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/callee-before.swiftdeps --output-filename=%t/callee-file-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/callee-after.swiftdeps --output-filename=%t/callee-file-after.yaml
// RUN: cat %t/callee-file-after.yaml %t/callee-file-before.yaml | %FileCheck --check-prefix=CHANGED-VALUE -DNAME=make %s

// RUN: %target-swift-frontend %{args} -o %t/builder-before.swiftmodule %t/builder-before.swift
// RUN: %target-swift-frontend %{args} -o %t/builder-after.swiftmodule %t/builder-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/builder-before.swiftmodule --output-filename=%t/builder-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/builder-after.swiftmodule --output-filename=%t/builder-after.yaml
// RUN: cat %t/builder-after.yaml %t/builder-before.yaml | %FileCheck --check-prefix=CHANGED-VALUE -DNAME=make %s
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/builder-before.swift -emit-reference-dependencies-path %t/builder-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/builder-after.swift -emit-reference-dependencies-path %t/builder-after.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/builder-before.swiftdeps --output-filename=%t/builder-file-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/builder-after.swiftdeps --output-filename=%t/builder-file-after.yaml
// RUN: cat %t/builder-file-after.yaml %t/builder-file-before.yaml | %FileCheck --check-prefix=CHANGED-VALUE -DNAME=make %s

// The new graph comes first, so a `CHANGED` check also requires its fingerprint.

// CHANGED-VALUE:      name: [[NAME]]{{$}}
// CHANGED-VALUE-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED-VALUE:      # Fine-grained v0
// CHANGED-VALUE:      name: [[NAME]]{{$}}
// CHANGED-VALUE-NOT:  [[FP]]
// CHANGED-VALUE:      sequenceNumber:

//--- body-before.swift
public protocol P {}
public struct Small: P { public init() {} }
public struct Big: P { var a = 0, b = 0; public init() {} }
public func make() -> some P { Small() }

//--- body-after.swift
public protocol P {}
public struct Small: P { public init() {} }
public struct Big: P { var a = 0, b = 0; public init() {} }
public func make() -> some P { Big() }

//--- callee-before.swift
public protocol P {}
public struct Small: P { public init() {} }
public struct Big: P { var a = 0, b = 0; public init() {} }
public func helper() -> Small { Small() }
public func make() -> some P { helper() }

//--- callee-after.swift
public protocol P {}
public struct Small: P { public init() {} }
public struct Big: P { var a = 0, b = 0; public init() {} }
public func helper() -> Big { Big() }
public func make() -> some P { helper() }

//--- builder-before.swift
public protocol P {}
public struct Small: P { public init() {} }
public struct Big: P { var a = 0, b = 0; public init() {} }
@resultBuilder public enum Builder { public static func buildBlock(_ part: Small) -> Small { part } }
@Builder public func make() -> some P { Small() }

//--- builder-after.swift
public protocol P {}
public struct Small: P { public init() {} }
public struct Big: P { var a = 0, b = 0; public init() {} }
@resultBuilder public enum Builder { public static func buildBlock(_ part: Small) -> Big { Big() } }
@Builder public func make() -> some P { Small() }
