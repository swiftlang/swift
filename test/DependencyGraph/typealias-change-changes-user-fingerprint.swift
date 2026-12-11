// In the module graph, a type's fingerprint must change when a typealias that
// it uses changes in another file, because clients don't record the
// typealias. Today only the arc catches `Name` and `Base`, at file scope, and
// removing the arc would miss them. Nothing catches `Helpers.Name`, inside a
// type's body. A new member in `Helpers` must not change the fingerprint,
// because `Helpers.Name` still resolves to the same type.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-before.swiftmodule %t/Types.swift %t/Aliases-before.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-before.swiftmodule --output-filename=%t/before.yaml

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-new-member.swiftmodule %t/Types.swift %t/Aliases-new-member.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-new-member.swiftmodule --output-filename=%t/new-member.yaml
// RUN: cat %t/before.yaml %t/new-member.yaml | %FileCheck --check-prefix=SAME -DTYPE=1A10UsesNestedV %s

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-file-scope.swiftmodule %t/Types.swift %t/Aliases-file-scope.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-file-scope.swiftmodule --output-filename=%t/file-scope.yaml
// RUN: cat %t/file-scope.yaml %t/before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A9UsesAliasV %s

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-header.swiftmodule %t/Types.swift %t/Aliases-header.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-header.swiftmodule --output-filename=%t/header.yaml
// RUN: cat %t/header.yaml %t/before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A8UsesBaseV %s

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-type-body.swiftmodule %t/Types.swift %t/Aliases-type-body.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-type-body.swiftmodule --output-filename=%t/type-body.yaml
// RUN: cat %t/type-body.yaml %t/before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A10UsesNestedV %s

// CHANGED:      context: [[TYPE]]{{$}}
// CHANGED-NEXT: name: ''
// CHANGED-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED:      # Fine-grained v0
// CHANGED:      context: [[TYPE]]{{$}}
// CHANGED-NEXT: name: ''
// CHANGED-NOT:  [[FP]]
// CHANGED:      sequenceNumber:

// SAME:      context: [[TYPE]]{{$}}
// SAME-NEXT: name: ''
// SAME-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// SAME:      # Fine-grained v0
// SAME:      context: [[TYPE]]{{$}}
// SAME-NEXT: name: ''
// SAME-NEXT: fingerprint: [[FP]]{{$}}

//--- Types.swift
public struct UsesAlias { public var name: Name = 0; public init() {} }
public struct UsesBase: Base { public init() {} }
public struct UsesNested { public var name: Helpers.Name = 0; public init() {} }

//--- Aliases-before.swift
public typealias Name = Int
public protocol P1 {}
public protocol P2 {}
public typealias Base = P1
public enum Helpers { public typealias Name = Int }

//--- Aliases-new-member.swift
public typealias Name = Int
public protocol P1 {}
public protocol P2 {}
public typealias Base = P1
public enum Helpers { public typealias Name = Int; public static func two() -> Int { 2 } }

//--- Aliases-file-scope.swift
public typealias Name = Int8
public protocol P1 {}
public protocol P2 {}
public typealias Base = P1
public enum Helpers { public typealias Name = Int }

//--- Aliases-header.swift
public typealias Name = Int
public protocol P1 {}
public protocol P2 {}
public typealias Base = P2
public enum Helpers { public typealias Name = Int }

//--- Aliases-type-body.swift
public typealias Name = Int
public protocol P1 {}
public protocol P2 {}
public typealias Base = P1
public enum Helpers { public typealias Name = Int8 }
