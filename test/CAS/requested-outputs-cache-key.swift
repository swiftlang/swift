/// The paths of the supplementary outputs are not part of the cache key, but
/// which outputs are requested is: a compilation that requests an output must
/// not hit a cache entry stored without it, and the other way around.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -scan-dependencies -module-name Test -module-cache-path %t/clang-module-cache -O \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   %/t/a.swift -o %t/deps.json -swift-version 5 -cache-compile-job -cas-path %t/cas

// RUN: %{python} %S/../../utils/swift-build-modules.py --cas %t/cas %swift_frontend_plain %t/deps.json -o %t/MyApp.cmd
// RUN: echo "\"-disable-implicit-string-processing-module-import\"" >> %t/MyApp.cmd
// RUN: echo "\"-disable-implicit-concurrency-module-import\"" >> %t/MyApp.cmd
// RUN: echo "\"-cache-compile-job\"" >> %t/MyApp.cmd
// RUN: echo "\"-cas-path\"" >> %t/MyApp.cmd
// RUN: echo "\"%t/cas\"" >> %t/MyApp.cmd
// RUN: echo "\"-Rcache-compile-job\"" >> %t/MyApp.cmd

/// Without IR.
// RUN: %empty-directory(%t/no-ir)
// RUN: %target-swift-frontend-plain -c -O -swift-version 5 -module-name Test @%t/MyApp.cmd %/t/a.swift \
// RUN:   -o %t/no-ir/a.o 2>&1 | %FileCheck %s --check-prefix=MISS

/// With IR on the command line: a cache miss, which writes the IR.
// RUN: %empty-directory(%t/ir)
// RUN: %target-swift-frontend-plain -c -O -swift-version 5 -module-name Test @%t/MyApp.cmd %/t/a.swift \
// RUN:   -o %t/ir/a.o -ir-output-path %t/ir/a.ll 2>&1 | %FileCheck %s --check-prefix=MISS
// RUN: %FileCheck %s --check-prefix=IR --input-file=%t/ir/a.ll

/// Both compilations hit their own cache entry, with other output paths.
// RUN: %empty-directory(%t/no-ir-1)
// RUN: %target-swift-frontend-plain -c -O -swift-version 5 -module-name Test @%t/MyApp.cmd %/t/a.swift \
// RUN:   -o %t/no-ir-1/a.o 2>&1 | %FileCheck %s --check-prefix=HIT-NO-IR --implicit-check-not=warning:
// RUN: %empty-directory(%t/ir-1)
// RUN: %target-swift-frontend-plain -c -O -swift-version 5 -module-name Test @%t/MyApp.cmd %/t/a.swift \
// RUN:   -o %t/ir-1/a.o -ir-output-path %t/ir-1/a.ll 2>&1 | %FileCheck %s --check-prefix=HIT-IR
// RUN: %FileCheck %s --check-prefix=IR --input-file=%t/ir-1/a.ll

/// The same outputs in a supplementary output file map share the cache entry,
/// since the kinds of the outputs are part of the key, but not how they are
/// requested or their paths. Requesting another output misses.
// RUN: sed -e "s|DIR|%/t|g" %t/map-ir.yaml.in > %t/map-ir.yaml
// RUN: sed -e "s|DIR|%/t|g" %t/map-ir-1.yaml.in > %t/map-ir-1.yaml
// RUN: sed -e "s|DIR|%/t|g" %t/map-ir-sil.yaml.in > %t/map-ir-sil.yaml
// RUN: %empty-directory(%t/map-ir)
// RUN: %target-swift-frontend-plain -c -O -swift-version 5 -module-name Test @%t/MyApp.cmd %/t/a.swift \
// RUN:   -o %t/map-ir/a.o -supplementary-output-file-map %t/map-ir.yaml 2>&1 | %FileCheck %s --check-prefix=HIT-MAP-IR -DDIR=map-ir
// RUN: %FileCheck %s --check-prefix=IR --input-file=%t/map-ir/a.ll
// RUN: %empty-directory(%t/map-ir-1)
// RUN: %target-swift-frontend-plain -c -O -swift-version 5 -module-name Test @%t/MyApp.cmd %/t/a.swift \
// RUN:   -o %t/map-ir-1/a.o -supplementary-output-file-map %t/map-ir-1.yaml 2>&1 | %FileCheck %s --check-prefix=HIT-MAP-IR -DDIR=map-ir-1
// RUN: %FileCheck %s --check-prefix=IR --input-file=%t/map-ir-1/a.ll
// RUN: %empty-directory(%t/map-ir-sil)
// RUN: %target-swift-frontend-plain -c -O -swift-version 5 -module-name Test @%t/MyApp.cmd %/t/a.swift \
// RUN:   -o %t/map-ir-sil/a.o -supplementary-output-file-map %t/map-ir-sil.yaml 2>&1 | %FileCheck %s --check-prefix=MISS
// RUN: %FileCheck %s --check-prefix=IR --input-file=%t/map-ir-sil/a.ll
// RUN: %FileCheck %s --check-prefix=SIL --input-file=%t/map-ir-sil/a.sil

// MISS: remark: cache miss for input
// MISS-NOT: remark: replay output file

// HIT-NO-IR: remark: replay output file '{{.*}}{{/|\\}}no-ir-1{{/|\\}}a.o'

// HIT-IR-DAG: remark: replay output file '{{.*}}{{/|\\}}ir-1{{/|\\}}a.o'
// HIT-IR-DAG: remark: replay output file '{{.*}}{{/|\\}}ir-1{{/|\\}}a.ll'

// HIT-MAP-IR-DAG: remark: replay output file '{{.*}}{{/|\\}}[[DIR]]{{/|\\}}a.o'
// HIT-MAP-IR-DAG: remark: replay output file '{{.*}}{{/|\\}}[[DIR]]{{/|\\}}a.ll'

// IR: define {{.*}}functionA
// SIL: sil {{.*}}functionA

//--- a.swift
public func functionA() -> Int { return 42 }

//--- map-ir.yaml.in
"DIR/a.swift":
  llvm-ir: "DIR/map-ir/a.ll"

//--- map-ir-1.yaml.in
"DIR/a.swift":
  llvm-ir: "DIR/map-ir-1/a.ll"

//--- map-ir-sil.yaml.in
"DIR/a.swift":
  llvm-ir: "DIR/map-ir-sil/a.ll"
  sil: "DIR/map-ir-sil/a.sil"
