// The SARIF options warn instead of silently writing no log; the format-valued flag is rejected.

// RUN: %swiftc_driver -disallow-use-new-driver -typecheck -serialize-diagnostics-sarif %s -### 2>&1 \
// RUN:   | %FileCheck %s -check-prefix=FLAG
// FLAG: warning: option '-serialize-diagnostics-sarif' is only supported in swift-driver

// RUN: %swift_driver -disallow-use-new-driver -serialize-diagnostics-sarif-path %t.sarif %s -### 2>&1 \
// RUN:   | %FileCheck %s -check-prefix=PATH
// PATH: warning: option '-serialize-diagnostics-sarif-path' is only supported in swift-driver

// RUN: %swift_driver -disallow-use-new-driver -serialize-diagnostics-sarif-path=%t.sarif %s -### 2>&1 \
// RUN:   | %FileCheck %s -check-prefix=PATH

// RUN: %swiftc_driver -disallow-use-new-driver -emit-module -module-name M %s -### \
// RUN:   -emit-module-serialize-diagnostics-sarif-path %t.emit-module.sarif \
// RUN:   -dependency-scan-serialize-diagnostics-sarif-path %t.scan.sarif 2>&1 \
// RUN:   | %FileCheck %s -check-prefix=JOBS
// JOBS-DAG: warning: option '-emit-module-serialize-diagnostics-sarif-path' is only supported in swift-driver
// JOBS-DAG: warning: option '-dependency-scan-serialize-diagnostics-sarif-path' is only supported in swift-driver

// The format-valued flag is gone, in either spelling.
// RUN: not %swiftc_driver -disallow-use-new-driver -typecheck -serialize-diagnostics=dia %s 2>&1 \
// RUN:   | %FileCheck %s -check-prefix=REMOVED-DIA
// RUN: not %swiftc_driver -disallow-use-new-driver -typecheck -serialize-diagnostics=sarif %s 2>&1 \
// RUN:   | %FileCheck %s -check-prefix=REMOVED-SARIF
// REMOVED-DIA: error: unknown argument: '-serialize-diagnostics=dia'
// REMOVED-SARIF: error: unknown argument: '-serialize-diagnostics=sarif'

// REQUIRES: cplusplus_driver
