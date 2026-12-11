/// Per-file LLVM IR in multi-threaded WMO is written through the output
/// backend, so it is cached and replayed together with the objects.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -scan-dependencies -module-name Test -module-cache-path %t/clang-module-cache -O \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   %/t/a.swift %/t/b.swift -o %t/deps.json -swift-version 5 -cache-compile-job -cas-path %t/cas

// RUN: %{python} %S/../../utils/swift-build-modules.py --cas %t/cas %swift_frontend_plain %t/deps.json -o %t/MyApp.cmd

/// IR paths on the command line: the first compile misses and writes the IR.
// RUN: %empty-directory(%t/cmd)
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O -num-threads 2 \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %/t/a.swift %/t/b.swift \
// RUN:   -ir-output-path %t/cmd/a.ll -ir-output-path %t/cmd/b.ll \
// RUN:   -o %t/cmd/a.o -o %t/cmd/b.o -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=CACHE-MISS
// RUN: %FileCheck %s --check-prefix=IR-A --input-file=%t/cmd/a.ll
// RUN: %FileCheck %s --check-prefix=IR-B --input-file=%t/cmd/b.ll

/// The same compile hits and replays both objects and both IR files.
// RUN: %empty-directory(%t/cmd)
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O -num-threads 2 \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %/t/a.swift %/t/b.swift \
// RUN:   -ir-output-path %t/cmd/a.ll -ir-output-path %t/cmd/b.ll \
// RUN:   -o %t/cmd/a.o -o %t/cmd/b.o -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=CACHE-HIT-CMD
// RUN: %FileCheck %s --check-prefix=IR-A --input-file=%t/cmd/a.ll
// RUN: %FileCheck %s --check-prefix=IR-B --input-file=%t/cmd/b.ll

/// IR paths in a supplementary output file map, with a different thread
/// count: the compile hits and replays the IR to the paths in the map.
// RUN: %empty-directory(%t/map)
// RUN: sed -e "s|DIR|%/t|g" %t/map.yaml.in > %t/map.yaml
// RUN: %target-swift-frontend-plain -c -cache-compile-job -cas-path %t/cas -O -num-threads 1 \
// RUN:   -swift-version 5 -module-name Test \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   @%t/MyApp.cmd %/t/a.swift %/t/b.swift -supplementary-output-file-map %t/map.yaml \
// RUN:   -o %t/map/a.o -o %t/map/b.o -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=CACHE-HIT-MAP
// RUN: %FileCheck %s --check-prefix=IR-A --input-file=%t/map/a.ll
// RUN: %FileCheck %s --check-prefix=IR-B --input-file=%t/map/b.ll

// CACHE-MISS: remark: cache miss for input

// CACHE-HIT-CMD-DAG: remark: replay output file '{{.*}}{{/|\\}}cmd{{/|\\}}a.o': id 'llvmcas://{{.*}}'
// CACHE-HIT-CMD-DAG: remark: replay output file '{{.*}}{{/|\\}}cmd{{/|\\}}b.o': id 'llvmcas://{{.*}}'
// CACHE-HIT-CMD-DAG: remark: replay output file '{{.*}}{{/|\\}}cmd{{/|\\}}a.ll': id 'llvmcas://{{.*}}'
// CACHE-HIT-CMD-DAG: remark: replay output file '{{.*}}{{/|\\}}cmd{{/|\\}}b.ll': id 'llvmcas://{{.*}}'

// CACHE-HIT-MAP-DAG: remark: replay output file '{{.*}}{{/|\\}}map{{/|\\}}a.ll': id 'llvmcas://{{.*}}'
// CACHE-HIT-MAP-DAG: remark: replay output file '{{.*}}{{/|\\}}map{{/|\\}}b.ll': id 'llvmcas://{{.*}}'

// IR-A: define {{.*}}functionA
// IR-B: define {{.*}}functionB

//--- a.swift
public func functionA() -> Int { return 42 }

//--- b.swift
public func functionB() -> Int { return 7 }

//--- map.yaml.in
"DIR/a.swift":
  llvm-ir: "DIR/map/a.ll"
"DIR/b.swift":
  llvm-ir: "DIR/map/b.ll"
