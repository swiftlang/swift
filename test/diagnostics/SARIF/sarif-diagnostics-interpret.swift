// Immediate mode writes a log in each format.

// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -interpret %s \
// RUN:   -serialize-diagnostics-path %t/interpret.dia -serialize-diagnostics-sarif-path %t/interpret.sarif
// RUN: c-index-test -read-diagnostics %t/interpret.dia 2>&1 | %FileCheck %s -check-prefix=DIA
// RUN: %FileCheck --input-file=%t/interpret.sarif %s -check-prefix=SARIF
// DIA: warning: initialization of immutable value 'unused' was never used
// SARIF: "text" : "initialization of immutable value 'unused' was never used

// REQUIRES: swift_interpreter
// REQUIRES: swift_sarif

func f() { let unused = 1 }
