/// Check that a failed scan removes the prior scan cache instead of
/// serializing a cache with partially resolved modules, and that the next scan
/// starts from scratch.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// DEFINE: %{scan} = %target-swift-frontend -scan-dependencies -module-name Test -module-load-mode prefer-interface \
// DEFINE:   -parse-stdlib -module-cache-path %t/module-cache -I %t/inputs -Rdependency-scan-cache \
// DEFINE:   -load-dependency-scan-cache -serialize-dependency-scan-cache -validate-prior-dependency-scan-cache \
// DEFINE:   -dependency-scan-cache-path %t/cache.moddepcache -o %t/deps.json

// RUN: %{scan} %t/main.swift
// RUN: test -f %t/cache.moddepcache

// RUN: not %{scan} %t/main-missing.swift 2>&1 | %FileCheck %s --check-prefix=FAIL
// FAIL: Incremental module scan: Re-using serialized module scanning dependency cache from:
// FAIL: error: unable to resolve module dependency: 'Missing'
// FAIL: Incremental module scan: Removing module scanning dependency cache due to scan failure: '{{.*}}cache.moddepcache'.
// FAIL-NOT: Serializing module scanning dependency cache
// RUN: not ls %t/cache.moddepcache

// RUN: %{scan} %t/main.swift 2>&1 | %FileCheck %s --check-prefix=RESCAN
// RESCAN: Incremental module scan: Failed to load module scanning dependency cache from: '{{.*}}cache.moddepcache', re-building scanner cache from scratch.
// RESCAN: Incremental module scan: Serializing module scanning dependency cache to: '{{.*}}cache.moddepcache'.

//--- inputs/A.swiftinterface
// swift-interface-format-version: 1.0
// swift-module-flags: -module-name A -parse-stdlib
public func a() {}

//--- main.swift
import A

//--- main-missing.swift
import A
import Missing
