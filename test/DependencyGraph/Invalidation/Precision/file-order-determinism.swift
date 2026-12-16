// Reordering source files passed to `-emit-module` (with overloads and
// multiple extensions) must produce identical fingerprints and skip clients.
// Guards baseline file-order determinism.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %empty-directory(%t/order1)
// RUN: %empty-directory(%t/order2)

// RUN: %emit-module-deps -module-name A -o %t/order1/A.swiftmodule \
// RUN:   %t/F1.swift %t/F2.swift
// RUN: %emit-module-deps -module-name A -o %t/order2/A.swiftmodule \
// RUN:   %t/F2.swift %t/F1.swift
// RUN: %compile-deps -module-name B -I %t/order1 \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/order1/A.swiftmodule %t/order2/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s
// RUN: %swift-dependency-tool --to-json \
// RUN:   --input-filename=%t/order1/A.swiftmodule \
// RUN:   | %FileCheck --check-prefix=JSON %s

// Ensure reversing `-emit-module` file order skips a cross-module client.
// CROSS: {{^}}client-Use: skip
// Ensure `--to-json` emits a valid JSON dependency graph object.
// JSON: {"allNodes":[

//--- F1.swift
public struct S1 {}
public func ov(_ x: Int) -> Int { x }
extension S1 { public func e1() -> Int { 1 } }
//--- F2.swift
public struct S2 {}
public func ov(_ x: String) -> String { x }
extension S1 { public func e2() -> Int { 2 } }
//--- client/Use.swift
import A
func use(_ s: S1) -> Int { s.e1() + s.e2() + ov(1) }
