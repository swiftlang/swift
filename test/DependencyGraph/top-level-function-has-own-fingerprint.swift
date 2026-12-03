// A top-level function must have its own fingerprint in both graphs. A new
// declaration next to it must keep the fingerprint. A new result type, or a
// new overload, which shares the function's node, must change it.
// rdar://188355949.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/before.swiftmodule %t/before.swift
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/before.swift \
// RUN:   -emit-reference-dependencies-path %t/before.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/before.swiftmodule --output-filename=%t/module-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/before.swiftdeps --output-filename=%t/file-before.yaml

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/new-declaration.swiftmodule %t/new-declaration.swift
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/new-declaration.swift \
// RUN:   -emit-reference-dependencies-path %t/new-declaration.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/new-declaration.swiftmodule --output-filename=%t/module-new-declaration.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/new-declaration.swiftdeps --output-filename=%t/file-new-declaration.yaml

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/signature.swiftmodule %t/signature.swift
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/signature.swift \
// RUN:   -emit-reference-dependencies-path %t/signature.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/signature.swiftmodule --output-filename=%t/module-signature.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/signature.swiftdeps --output-filename=%t/file-signature.yaml

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/overload.swiftmodule %t/overload.swift
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/overload.swift \
// RUN:   -emit-reference-dependencies-path %t/overload.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/overload.swiftmodule --output-filename=%t/module-overload.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/overload.swiftdeps --output-filename=%t/file-overload.yaml

// RUN: cat %t/module-before.yaml %t/module-new-declaration.yaml | %FileCheck --check-prefix=SAME %s
// RUN: cat %t/file-before.yaml %t/file-new-declaration.yaml | %FileCheck --check-prefix=SAME %s
// RUN: cat %t/module-signature.yaml %t/module-before.yaml | %FileCheck --check-prefix=CHANGED %s
// RUN: cat %t/file-signature.yaml %t/file-before.yaml | %FileCheck --check-prefix=CHANGED %s
// RUN: cat %t/module-overload.yaml %t/module-before.yaml | %FileCheck --check-prefix=CHANGED %s
// RUN: cat %t/file-overload.yaml %t/file-before.yaml | %FileCheck --check-prefix=CHANGED %s

// `SAME` requires both fingerprints. For `CHANGED`, the new graph comes first,
// so the check also requires its fingerprint.

// SAME:      name: unrelated{{$}}
// SAME-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// SAME:      # Fine-grained v0
// SAME:      name: unrelated{{$}}
// SAME-NEXT: fingerprint: [[FP]]{{$}}

// CHANGED:      name: unrelated{{$}}
// CHANGED-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED:      # Fine-grained v0
// CHANGED:      name: unrelated{{$}}
// CHANGED-NOT:  [[FP]]
// CHANGED:      sequenceNumber:

//--- before.swift
public func unrelated(_ x: Any) -> Int { 0 }

//--- new-declaration.swift
public func unrelated(_ x: Any) -> Int { 0 }
private func probe() -> Int { 2 }

//--- signature.swift
public func unrelated(_ x: Any) -> String { "0" }

//--- overload.swift
public func unrelated(_ x: Any) -> Int { 0 }
public func unrelated(_ x: Int) -> Int { 1 }
