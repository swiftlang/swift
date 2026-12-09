/// Check that the incremental scan does not reuse a cached module that was not
/// a dependency in the last scan, since it is not validated and can be stale.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// DEFINE: %{scan} = %target-swift-frontend -scan-dependencies -module-name T1 -module-load-mode prefer-interface -parse-stdlib \
// DEFINE:   -module-cache-path %t/module-cache -I %t/inputs -cache-compile-job -cas-path %t/cas \
// DEFINE:   -Rdependency-scan-cache -load-dependency-scan-cache -serialize-dependency-scan-cache \
// DEFINE:   -validate-prior-dependency-scan-cache -dependency-scan-cache-path %t/t1.moddepcache -o %t/deps.json

/// Scan with a dependency on Y, which depends on X, then without it. X and Y
/// stay in the scan cache.
// RUN: %{scan} %t/t1-y.swift
// RUN: %{scan} %t/t1-none.swift

/// Remove CAS, then scan with a dependency on W, which also depends on X. The
/// cached X has a cache key that is no longer in CAS, which W cannot use.
// RUN: rm -rf %t/cas
// RUN: %{scan} %t/t1-w.swift 2>&1 | %FileCheck %s --implicit-check-not=error:
// CHECK-DAG: Incremental module scan: Dependency info for module 'X' invalidated because it was not a dependency in the last scan.
// CHECK-DAG: Incremental module scan: Dependency info for module 'Y' invalidated because it was not a dependency in the last scan.

//--- inputs/X.swiftinterface
// swift-interface-format-version: 1.0
// swift-module-flags: -module-name X -parse-stdlib
public func x() {}

//--- inputs/Y.swiftinterface
// swift-interface-format-version: 1.0
// swift-module-flags: -module-name Y -parse-stdlib
import X
public func y() {}

//--- inputs/W.swiftinterface
// swift-interface-format-version: 1.0
// swift-module-flags: -module-name W -parse-stdlib
import X
public func w() {}

//--- t1-y.swift
import Y

//--- t1-none.swift

//--- t1-w.swift
import W
