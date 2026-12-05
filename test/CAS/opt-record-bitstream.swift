// REQUIRES: VENDOR=apple

/// FIXME: With compilation caching, the object file doesn't refer to the
/// bitstream optimization record yet: the record path is not part of the
/// cache key, so an object file replayed from the cache would refer to the
/// record of another compilation. It should refer to the record by CAS ID
/// instead (rdar://194326076).

// RUN: %empty-directory(%t)

// RUN: %target-swift-frontend -scan-dependencies -module-name Test -module-cache-path %t/clang-module-cache -O \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   %s -o %t/deps.json -swift-version 5 -cache-compile-job -cas-path %t/cas

// RUN: %{python} %S/../../utils/swift-build-modules.py --cas %t/cas %swift_frontend_plain %t/deps.json -o %t/MyApp.cmd

/// A cache miss writes the record, but no remarks section.
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O \
// RUN:   -save-optimization-record=bitstream -save-optimization-record-path %t/record.opt.bitstream \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %s -o %t/test.o -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=CACHE-MISS
// RUN: %llvm-bcanalyzer -dump %t/record.opt.bitstream | %FileCheck %s --check-prefix=BITSTREAM
// RUN: otool -l %t/test.o | %FileCheck %s --check-prefix=OBJ

/// A cache hit replays the record, and an object file without a remarks
/// section.
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O \
// RUN:   -save-optimization-record=bitstream -save-optimization-record-path %t/record-1.opt.bitstream \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %s -o %t/test-1.o -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=CACHE-HIT
// RUN: otool -l %t/test-1.o | %FileCheck %s --check-prefix=OBJ
// RUN: %llvm-bcanalyzer -dump %t/record-1.opt.bitstream | %FileCheck %s --check-prefix=BITSTREAM
// RUN: cmp %t/record.opt.bitstream %t/record-1.opt.bitstream

// CACHE-MISS: remark: cache miss for input
// CACHE-HIT-DAG: remark: replay output file '{{.*}}{{/|\\}}test-1.o': id 'llvmcas://{{.*}}'
// CACHE-HIT-DAG: remark: replay output file '{{.*}}{{/|\\}}record-1.opt.bitstream': id 'llvmcas://{{.*}}'

// BITSTREAM: <Remark

// OBJ: sectname __text
// OBJ-NOT: sectname __remarks

var a: Int = 1

func foo() {
  a = 2
}

public func bar() {
  foo()
}
