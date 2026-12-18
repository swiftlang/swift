/// Optimization records with several files, the way Swift Build requests them
/// (per-file entries in a supplementary output file map, together with LLVM
/// IR): a cache hit replays the records with the other outputs.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %empty-directory(%t/batch)
// RUN: %empty-directory(%t/wmo)
// RUN: sed -e "s|DIR|%/t|g" %t/batch.yaml.in > %t/batch.yaml
// RUN: sed -e "s|DIR|%/t|g" %t/wmo.yaml.in > %t/wmo.yaml

// RUN: %target-swift-frontend -scan-dependencies -module-name Test -module-cache-path %t/clang-module-cache -O \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   %/t/a.swift %/t/b.swift -o %t/deps.json -swift-version 5 -cache-compile-job -cas-path %t/cas

// RUN: %{python} %S/../../utils/swift-build-modules.py --cas %t/cas %swift_frontend_plain %t/deps.json -o %t/MyApp.cmd

/// Batch mode: two primary files.
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O -save-optimization-record \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd -primary-file %/t/a.swift -primary-file %/t/b.swift \
// RUN:   -supplementary-output-file-map %t/batch.yaml -o %t/batch/a.o -o %t/batch/b.o \
// RUN:   -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=MISS
// RUN: grep -q "functionA" %t/batch/a.opt.yaml
// RUN: grep -q "functionB" %t/batch/b.opt.yaml

// RUN: %empty-directory(%t/batch/miss)
// RUN: mv %t/batch/a.o %t/batch/b.o %t/batch/a.ll %t/batch/b.ll %t/batch/a.opt.yaml %t/batch/b.opt.yaml %t/batch/miss
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O -save-optimization-record \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd -primary-file %/t/a.swift -primary-file %/t/b.swift \
// RUN:   -supplementary-output-file-map %t/batch.yaml -o %t/batch/a.o -o %t/batch/b.o \
// RUN:   -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=HIT -DDIR=batch
// RUN: diff %t/batch/miss/a.opt.yaml %t/batch/a.opt.yaml
// RUN: diff %t/batch/miss/b.opt.yaml %t/batch/b.opt.yaml

/// Multi-threaded WMO.
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O -num-threads 2 -save-optimization-record \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %/t/a.swift %/t/b.swift \
// RUN:   -supplementary-output-file-map %t/wmo.yaml -o %t/wmo/a.o -o %t/wmo/b.o \
// RUN:   -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=MISS
// RUN: grep -q "functionA" %t/wmo/a.opt.yaml
// RUN: grep -q "functionB" %t/wmo/b.opt.yaml

// RUN: %empty-directory(%t/wmo/miss)
// RUN: mv %t/wmo/a.o %t/wmo/b.o %t/wmo/a.ll %t/wmo/b.ll %t/wmo/a.opt.yaml %t/wmo/b.opt.yaml %t/wmo/miss
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O -num-threads 2 -save-optimization-record \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %/t/a.swift %/t/b.swift \
// RUN:   -supplementary-output-file-map %t/wmo.yaml -o %t/wmo/a.o -o %t/wmo/b.o \
// RUN:   -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=HIT -DDIR=wmo
// RUN: diff %t/wmo/miss/a.opt.yaml %t/wmo/a.opt.yaml
// RUN: diff %t/wmo/miss/b.opt.yaml %t/wmo/b.opt.yaml

// MISS: remark: cache miss for input

// HIT-DAG: remark: replay output file '{{.*}}[[DIR]]{{/|\\}}a.o': id 'llvmcas://{{.*}}'
// HIT-DAG: remark: replay output file '{{.*}}[[DIR]]{{/|\\}}b.o': id 'llvmcas://{{.*}}'
// HIT-DAG: remark: replay output file '{{.*}}[[DIR]]{{/|\\}}a.ll': id 'llvmcas://{{.*}}'
// HIT-DAG: remark: replay output file '{{.*}}[[DIR]]{{/|\\}}b.ll': id 'llvmcas://{{.*}}'
// HIT-DAG: remark: replay output file '{{.*}}[[DIR]]{{/|\\}}a.opt.yaml': id 'llvmcas://{{.*}}'
// HIT-DAG: remark: replay output file '{{.*}}[[DIR]]{{/|\\}}b.opt.yaml': id 'llvmcas://{{.*}}'


//--- a.swift
public func functionA() -> Int { return 42 }

//--- b.swift
public func functionB() -> String { return "hello" }

//--- batch.yaml.in
"DIR/a.swift":
  llvm-ir: "DIR/batch/a.ll"
  yaml-opt-record: "DIR/batch/a.opt.yaml"
"DIR/b.swift":
  llvm-ir: "DIR/batch/b.ll"
  yaml-opt-record: "DIR/batch/b.opt.yaml"

//--- wmo.yaml.in
"DIR/a.swift":
  llvm-ir: "DIR/wmo/a.ll"
  yaml-opt-record: "DIR/wmo/a.opt.yaml"
"DIR/b.swift":
  llvm-ir: "DIR/wmo/b.ll"
  yaml-opt-record: "DIR/wmo/b.opt.yaml"
