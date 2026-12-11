// Overloads of a top-level function share one node, because a node's key holds
// only the base name. A new overload must change the node's fingerprint in
// both graphs, and the node must keep a fingerprint instead of losing it.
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
// RUN:   -o %t/overload.swiftmodule %t/overload.swift
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/overload.swift \
// RUN:   -emit-reference-dependencies-path %t/overload.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/overload.swiftmodule --output-filename=%t/module-overload.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/overload.swiftdeps --output-filename=%t/file-overload.yaml

// RUN: cat %t/module-overload.yaml %t/module-before.yaml | %FileCheck %s
// RUN: cat %t/file-overload.yaml %t/file-before.yaml | %FileCheck %s

// The new graph comes first, so the check also requires its fingerprint.

// CHECK:      name: unrelated{{$}}
// CHECK-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHECK:      # Fine-grained v0
// CHECK:      name: unrelated{{$}}
// CHECK-NOT:  [[FP]]
// CHECK:      sequenceNumber:

//--- before.swift
public func unrelated(_ x: Any) -> Int { 0 }

//--- overload.swift
public func unrelated(_ x: Any) -> Int { 0 }
public func unrelated(_ x: Int) -> Int { 1 }
