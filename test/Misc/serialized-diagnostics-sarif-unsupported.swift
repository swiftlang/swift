// A SARIF log is rejected by a compiler that cannot serialize SARIF, rather
// than being accepted and silently producing no log, however it is requested.

// RUN: %empty-directory(%t)
// RUN: not %target-swift-frontend -typecheck -serialize-diagnostics-sarif %s 2>&1 | %FileCheck %s
// RUN: not %target-swift-frontend -typecheck -serialize-diagnostics-sarif-path %t/out.sarif %s 2>&1 | %FileCheck %s
// RUN: echo "{\"%/s\": {\"sarif-diagnostics\": \"%/t/map.sarif\"}}" > %t/map.json
// RUN: not %target-swift-frontend -typecheck -primary-file %/s -supplementary-output-file-map %t/map.json 2>&1 | %FileCheck %s
// RUN: %swift-scan-test -action scan_dependency -- %target-swift-frontend -parse-stdlib %s \
// RUN:   -serialize-diagnostics-sarif-path %t/scan.sarif > %t/scan.txt 2>&1 || true
// RUN: %FileCheck --input-file=%t/scan.txt %s
// RUN: test ! -e %t/scan.sarif
// CHECK: error: serializing diagnostics to SARIF is not supported by this compiler build

// A binary log alone is unaffected.
// RUN: %target-swift-frontend -typecheck -serialize-diagnostics-path %t/out.dia %s
// RUN: test -f %t/out.dia

// UNSUPPORTED: swift_sarif

func f() { let unused = 1 }
