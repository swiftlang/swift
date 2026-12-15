// Adding an unrelated top-level struct to a file must not recompile another
// file that calls only `util()`. Today the edit rotates `Node 0`, whose arc to
// `util()` invalidates `UsesUtil.swift`.
// rdar://71597463.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %compile-deps -module-name A -primary-file %t/before/Util.swift \
// RUN:   %t/UsesUtil.swift \
// RUN:   -emit-reference-dependencies-path %t/Util-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Util.swift \
// RUN:   %t/UsesUtil.swift \
// RUN:   -emit-reference-dependencies-path %t/Util-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/UsesUtil.swift \
// RUN:   %t/before/Util.swift \
// RUN:   -emit-reference-dependencies-path %t/UsesUtil.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Util-before.swiftdeps %t/Util-after.swiftdeps \
// RUN:   --users %t/UsesUtil.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding `struct Later` skips an intra-module caller of `util()`.
// INTRA: {{^}}UsesUtil: skip

//--- UsesUtil.swift
func f() -> Int { util() }
//--- before/Util.swift
public func util() -> Int { 0 }
//--- after/Util.swift
public func util() -> Int { 0 }
struct Later {}
