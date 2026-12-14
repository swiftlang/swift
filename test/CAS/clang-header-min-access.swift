/// The minimum access level of the generated header changes the header, so it
/// is part of the cache key.

// RUN: %empty-directory(%t)

// RUN: %target-swift-frontend -scan-dependencies -module-name Core -package-name Core -module-cache-path %t/clang-module-cache \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   %s -o %t/deps.json -swift-version 5 -cache-compile-job -cas-path %t/cas

// RUN: %{python} %S/../../utils/swift-build-modules.py --cas %t/cas %swift_frontend_plain %t/deps.json -o %t/MyApp.cmd

// RUN: %target-swift-frontend-plain -typecheck -cache-compile-job -cas-path %t/cas \
// RUN:   -swift-version 5 -module-name Core -package-name Core \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %s -emit-clang-header-path %t/public.h -clang-header-expose-decls=all-public \
// RUN:   -emit-clang-header-min-access public -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=MISS
// RUN: %FileCheck %s --check-prefix=PUBLIC --input-file=%t/public.h

/// A different minimum access level misses the cache, and emits another header.
// RUN: %target-swift-frontend-plain -typecheck -cache-compile-job -cas-path %t/cas \
// RUN:   -swift-version 5 -module-name Core -package-name Core \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %s -emit-clang-header-path %t/internal.h -clang-header-expose-decls=all-public \
// RUN:   -emit-clang-header-min-access internal -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=MISS
// RUN: %FileCheck %s --check-prefix=INTERNAL --input-file=%t/internal.h

// MISS: remark: cache miss for input
// MISS-NOT: remark: replay output file

// PUBLIC-NOT: internalFunc
// PUBLIC: publicFunc
// PUBLIC-NOT: internalFunc

// INTERNAL: internalFunc

public func publicFunc(_ x: Int) -> Int {
  return x
}

internal func internalFunc(_ x: Int) -> Int {
  return x
}
