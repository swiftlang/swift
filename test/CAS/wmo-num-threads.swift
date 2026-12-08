/// In whole-module mode, compiling with threads produces one object file per
/// input file instead of one for the module, so the two don't share a cache
/// entry. The thread count itself doesn't change the outputs, so it doesn't
/// prevent cache hits.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -scan-dependencies -module-name Test -module-cache-path %t/clang-module-cache -O \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   %t/a.swift %t/b.swift -o %t/deps.json -swift-version 5 -cache-compile-job -cas-path %t/cas

// RUN: %{python} %S/../../utils/swift-build-modules.py --cas %t/cas %swift_frontend_plain %t/deps.json -o %t/MyApp.cmd

/// One object file per input file.
// RUN: %empty-directory(%t/threads)
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O -num-threads 2 \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %t/a.swift %t/b.swift -o %t/threads/a.o -o %t/threads/b.o \
// RUN:   -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=MISS

/// One object file for the module: it doesn't replay the first object file.
// RUN: %empty-directory(%t/single)
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %t/a.swift %t/b.swift -o %t/single/Test.o \
// RUN:   -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=MISS
// RUN: %llvm-nm %t/single/Test.o | %FileCheck %s --check-prefix=SYMBOLS

/// A different thread count shares the cache entry of the first compilation.
// RUN: %empty-directory(%t/one-thread)
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O -num-threads 1 \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %t/a.swift %t/b.swift -o %t/one-thread/a.o -o %t/one-thread/b.o \
// RUN:   -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=HIT

// MISS: remark: cache miss for input
// MISS-NOT: remark: replay output file

// HIT-DAG: remark: replay output file '{{.*}}{{/|\\}}one-thread{{/|\\}}a.o': id 'llvmcas://{{.*}}'
// HIT-DAG: remark: replay output file '{{.*}}{{/|\\}}one-thread{{/|\\}}b.o': id 'llvmcas://{{.*}}'

// SYMBOLS-DAG: T {{_?}}$s4Test9functionASiyF
// SYMBOLS-DAG: T {{_?}}$s4Test9functionBSiyF

//--- a.swift
public func functionA() -> Int { return 42 }

//--- b.swift
public func functionB() -> Int { return 7 }
