/// Check that a scan that fails to resolve a module still reports a partial
/// dependency graph, in which the module that failed has no module path, and
/// that it does not serialize the scan cache. Here the failure comes from the
/// action cache already holding a conflicting result for the cache key of a
/// binary module dependency.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-module -parse-stdlib -module-name B %t/B.swift -o %t/inputs/B.swiftmodule

/// The cache key of a binary module is the CAS ID of its content.
// RUN: llvm-cas make-blob --cas %t/cas --data %t/inputs/B.swiftmodule > %t/B.casid
// RUN: llvm-cas make-blob --cas %t/cas --data %t/B.swift > %t/conflict.casid
// RUN: llvm-cas put-cache-key --cas %t/cas @%t/B.casid @%t/conflict.casid

// RUN: not %target-swift-frontend -scan-dependencies -module-name Test -parse-stdlib \
// RUN:   -module-cache-path %t/module-cache -I %t/inputs -cache-compile-job -cas-path %t/cas \
// RUN:   -Rdependency-scan-cache -serialize-dependency-scan-cache -dependency-scan-cache-path %t/cache.moddepcache \
// RUN:   %t/main.swift -o %t/deps.json 2>&1 | %FileCheck %s --check-prefix=DIAG
// DIAG: error: CAS error encountered during adding binary module dependencies cache entry:
// DIAG: Incremental module scan: Removing module scanning dependency cache due to scan failure:
// RUN: not ls %t/cache.moddepcache

// RUN: %validate-json %t/deps.json | %FileCheck %s
// CHECK: "mainModuleName": "Test"
// CHECK:      "modulePath": "",
// CHECK-NOT:  "modulePath"
// CHECK:      "moduleInterfacePath": "{{.*}}W.swiftinterface"
// CHECK:      "modulePath": "{{.*}}B.swiftmodule",

//--- B.swift
public func b() {}

//--- inputs/W.swiftinterface
// swift-interface-format-version: 1.0
// swift-module-flags: -module-name W -parse-stdlib
import B
public func w() {}

//--- main.swift
import W
