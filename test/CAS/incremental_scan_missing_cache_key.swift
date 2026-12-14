/// Check that the incremental scan invalidates a module whose cache key is
/// missing from CAS even though its other CAS inputs are present, which can
/// happen when another scan with a different configuration re-creates those
/// inputs after the CAS is removed.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// DEFINE: %{scan} = %target-swift-frontend -scan-dependencies -module-load-mode prefer-interface -parse-stdlib \
// DEFINE:   -module-cache-path %t/module-cache -I %t/inputs -cache-compile-job -cas-path %t/cas \
// DEFINE:   -Rdependency-scan-cache -load-dependency-scan-cache -serialize-dependency-scan-cache \
// DEFINE:   -validate-prior-dependency-scan-cache

/// Scan T1, which depends on X through Y.
// RUN: %{scan} -module-name T1 %t/t1.swift -o %t/t1.json -dependency-scan-cache-path %t/t1.moddepcache

/// Nothing is invalidated when CAS is unchanged.
// RUN: %{scan} -module-name T1 %t/t1.swift -o %t/t1.json -dependency-scan-cache-path %t/t1.moddepcache 2>&1 | \
// RUN:   %FileCheck %s --check-prefix=REUSE --implicit-check-not=invalidated
// REUSE: Incremental module scan: Re-using serialized module scanning dependency cache from:

/// Remove CAS, then scan T2 with a different configuration. This re-creates the
/// CAS file system of X but not the cache key of X used by T1.
// RUN: rm -rf %t/cas
// RUN: %{scan} -module-name T2 %t/t2.swift -o %t/t2.json -dependency-scan-cache-path %t/t2.moddepcache -Xcc -DT2

// RUN: %{scan} -module-name T1 %t/t1.swift -o %t/t1.json -dependency-scan-cache-path %t/t1.moddepcache 2>&1 | \
// RUN:   %FileCheck %s --check-prefix=INVALIDATE
// INVALIDATE: Incremental module scan: Dependency info for module 'X' invalidated due to missing CAS input
// INVALIDATE: Incremental module scan: Dependency info for module 'Y' invalidated due to an out-of-date dependency.
// INVALIDATE-NOT: error:

//--- inputs/X.swiftinterface
// swift-interface-format-version: 1.0
// swift-module-flags: -module-name X -parse-stdlib
public func x() {}

//--- inputs/Y.swiftinterface
// swift-interface-format-version: 1.0
// swift-module-flags: -module-name Y -parse-stdlib
import X
import CY
public func y() {}

//--- inputs/module.modulemap
module CY {
  header "CY.h"
  export *
}

//--- inputs/CY.h
void cy(void);

//--- t1.swift
import Y

//--- t2.swift
import X
