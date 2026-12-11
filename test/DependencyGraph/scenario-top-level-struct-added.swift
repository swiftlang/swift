// Adding a struct to a file must not recompile the other files that use only
// the existing declarations in it. Today the edit changes the file's
// source-file node, which has an arc to `util()`, so `UsesUtil.swift`
// recompiles.
// rdar://71597463.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/Util.swift %t/UsesUtil.swift \
// RUN:   -emit-reference-dependencies-path %t/Util-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/Util.swift %t/UsesUtil.swift \
// RUN:   -emit-reference-dependencies-path %t/Util-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/UsesUtil.swift %t/before/Util.swift \
// RUN:   -emit-reference-dependencies-path %t/UsesUtil.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/Util-before.swiftdeps %t/Util-after.swiftdeps --users \
// RUN:   %t/UsesUtil.swiftdeps | %FileCheck --check-prefix=INTRA %s

// INTRA: {{^}}UsesUtil: skip

//--- UsesUtil.swift
func f() -> Int { util() }
//--- before/Util.swift
public func util() -> Int { 0 }
//--- after/Util.swift
public func util() -> Int { 0 }
struct Later {}
