// swift-api-digester writes no SARIF log, so it rejects the SARIF path option
// rather than silently ignoring it.

// RUN: %empty-directory(%t)
// RUN: not %api-digester -diagnose-sdk -serialize-diagnostics-sarif-path %t/result.sarif -empty-baseline -module color 2>&1 | %FileCheck %s
// RUN: not %api-digester -diagnose-sdk -serialize-diagnostics-sarif-path=%t/result.sarif -empty-baseline -module color 2>&1 | %FileCheck %s
// RUN: test ! -e %t/result.sarif
// CHECK: error: unknown argument '-serialize-diagnostics-sarif-path
