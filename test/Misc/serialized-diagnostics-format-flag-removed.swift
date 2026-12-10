// '-serialize-diagnostics=<format>' is no longer accepted, in either spelling.

// RUN: not %target-swift-frontend -typecheck -serialize-diagnostics=dia %s 2>&1 | %FileCheck %s -check-prefix=DIA
// RUN: not %target-swift-frontend -typecheck -serialize-diagnostics=sarif %s 2>&1 | %FileCheck %s -check-prefix=SARIF
// DIA: error: unknown argument: '-serialize-diagnostics=dia'
// SARIF: error: unknown argument: '-serialize-diagnostics=sarif'

func f() {}
