// An edit to a type's header must change its fingerprint in both graphs:
// `final`, a conformance, or a global-actor attribute. Today the fingerprint
// covers only the body, so only the arc catches the edit, and removing the arc
// would miss it.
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
// RUN:   -o %t/final.swiftmodule %t/final.swift
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/final.swift \
// RUN:   -emit-reference-dependencies-path %t/final.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/final.swiftmodule --output-filename=%t/module-final.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/final.swiftdeps --output-filename=%t/file-final.yaml
// RUN: cat %t/module-final.yaml %t/module-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A1CC %s
// RUN: cat %t/file-final.yaml %t/file-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A1CC %s

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/conformance.swiftmodule %t/conformance.swift
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/conformance.swift \
// RUN:   -emit-reference-dependencies-path %t/conformance.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/conformance.swiftmodule --output-filename=%t/module-conformance.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/conformance.swiftdeps --output-filename=%t/file-conformance.yaml
// RUN: cat %t/module-conformance.yaml %t/module-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A1SV %s
// RUN: cat %t/file-conformance.yaml %t/file-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A1SV %s

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/attribute.swiftmodule %t/attribute.swift
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/attribute.swift \
// RUN:   -emit-reference-dependencies-path %t/attribute.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/attribute.swiftmodule --output-filename=%t/module-attribute.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/attribute.swiftdeps --output-filename=%t/file-attribute.yaml
// RUN: cat %t/module-attribute.yaml %t/module-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A1SV %s
// RUN: cat %t/file-attribute.yaml %t/file-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A1SV %s

// `1A1CC` is `C`, and `1A1SV` is `S`. The new graph comes first, so the check
// also requires its fingerprint.

// CHANGED:      context: [[TYPE]]{{$}}
// CHANGED-NEXT: name: ''
// CHANGED-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED:      # Fine-grained v0
// CHANGED:      context: [[TYPE]]{{$}}
// CHANGED-NEXT: name: ''
// CHANGED-NOT:  [[FP]]
// CHANGED:      sequenceNumber:

//--- before.swift
public class C { public init() {} }
public struct S { public init() {} }

//--- final.swift
public final class C { public init() {} }
public struct S { public init() {} }

//--- conformance.swift
public class C { public init() {} }
public struct S: Hashable { public init() {} }

//--- attribute.swift
public class C { public init() {} }
@MainActor public struct S { public init() {} }
