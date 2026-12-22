// Check that the frontend re-runs itself if it crashes in a SIL pass:
// First with -sil-verify-all -compiler-assertions and then with -sil-print-before=<n>.
// The crash is triggered by -sil-crash-on-pass.

// UNSUPPORTED: OS=windows-msvc

// Crash in a pass of the optimization pipeline.
// RUN: not --crash %target-swift-frontend -emit-sil -O -module-name=test %s -Xllvm -sil-crash-on-pass=cond-fail-optimization 2>&1 | %FileCheck %s

// CHECK:         While running pass #[[N:[0-9]+]] SILFunctionTransform "CondFailOptimization"
// CHECK:         The compiler crashed in SIL pass #[[N]]. Re-running the compilation with -sil-verify-all -compiler-assertions (this may take a while):
// CHECK:         Program arguments: {{.*}} -sil-verify-all -compiler-assertions
// CHECK:         While running pass #[[N]] SILFunctionTransform "CondFailOptimization"
// CHECK:         The compiler crashed in SIL pass #[[N]]. Re-running the compilation with -Xllvm -sil-print-before=[[N]] (this may take a while):
// CHECK:         *** SIL function before  #[[N]], stage {{.*}} CondFailOptimization (cond-fail-optimization)
// CHECK:         Program arguments: {{.*}} -sil-verify-all -compiler-assertions -Xllvm -sil-print-before=[[N]]
// CHECK:         While running pass #[[N]] SILFunctionTransform "CondFailOptimization"
// CHECK-NOT:     Re-running the compilation

// Crash in a pass of the mandatory pipeline.
// RUN: not --crash %target-swift-frontend -emit-sil -Onone -module-name=test %s -Xllvm -sil-crash-on-pass=diagnose-infinite-recursion 2>&1 | %FileCheck --check-prefix=MANDATORY %s

// MANDATORY:     While running pass #[[N:[0-9]+]] SILFunctionTransform "DiagnoseInfiniteRecursion"
// MANDATORY:     The compiler crashed in SIL pass #[[N]]. Re-running the compilation with -sil-verify-all -compiler-assertions (this may take a while):
// MANDATORY:     While running pass #[[N]] SILFunctionTransform "DiagnoseInfiniteRecursion"
// MANDATORY:     The compiler crashed in SIL pass #[[N]]. Re-running the compilation with -Xllvm -sil-print-before=[[N]] (this may take a while):
// MANDATORY:     *** SIL function before  #[[N]], stage {{.*}} DiagnoseInfiniteRecursion (diagnose-infinite-recursion)
// MANDATORY:     While running pass #[[N]] SILFunctionTransform "DiagnoseInfiniteRecursion"
// MANDATORY-NOT: Re-running the compilation

// Crash in a module pass: no re-run with -sil-print-before, because the SIL of a module can be huge.
// RUN: not --crash %target-swift-frontend -emit-sil -O -module-name=test %s -Xllvm -sil-crash-on-pass=stack-protection 2>&1 | %FileCheck --check-prefix=MODULEPASS %s

// MODULEPASS:     While running pass #[[N:[0-9]+]] SILModuleTransform "StackProtection"
// MODULEPASS:     The compiler crashed in SIL pass #[[N]]. Re-running the compilation with -sil-verify-all -compiler-assertions (this may take a while):
// MODULEPASS:     While running pass #[[N]] SILModuleTransform "StackProtection"
// MODULEPASS-NOT: Re-running the compilation

// An existing -sil-print-before option only suppresses the second re-run.
// RUN: not --crash %target-swift-frontend -emit-sil -O -module-name=test %s -Xllvm -sil-crash-on-pass=cond-fail-optimization -Xllvm -sil-print-before=xyz 2>&1 | %FileCheck --check-prefix=PRINTBEFORE %s

// PRINTBEFORE:     Re-running the compilation with -sil-verify-all -compiler-assertions (this may take a while):
// PRINTBEFORE:     While running pass #{{[0-9]+}} SILFunctionTransform "CondFailOptimization"
// PRINTBEFORE-NOT: Re-running the compilation

// An existing -compiler-assertions option is not added again.
// RUN: not --crash %target-swift-frontend -emit-sil -O -module-name=test %s -compiler-assertions -Xllvm -sil-crash-on-pass=cond-fail-optimization 2>&1 | %FileCheck --check-prefix=ASSERTIONS %s

// ASSERTIONS:     Re-running the compilation with -sil-verify-all (this may take a while):
// ASSERTIONS-NOT: -compiler-assertions {{.*}}-compiler-assertions
// ASSERTIONS:     Re-running the compilation with -Xllvm -sil-print-before=

// RUN: env SWIFT_DISABLE_SIL_PASS_CRASH_RERUN=1 not --crash %target-swift-frontend -emit-sil -O -module-name=test %s -Xllvm -sil-crash-on-pass=cond-fail-optimization 2>&1 | %FileCheck --check-prefix=DISABLED %s

// DISABLED:      While running pass #{{[0-9]+}} SILFunctionTransform "CondFailOptimization"
// DISABLED-NOT:  Re-running the compilation

public func test(_ a: [Int], _ i: Int) -> Int {
  return a[i] + 1
}
// RUN: not --crash %target-swift-frontend -enable-sil-opaque-values -emit-sil -O -module-name=test %s -Xllvm -sil-crash-on-pass=cond-fail-optimization > /dev/null
// RUN: not --crash %target-swift-frontend -enable-sil-opaque-values -emit-sil -Onone -module-name=test %s -Xllvm -sil-crash-on-pass=diagnose-infinite-recursion > /dev/null
// RUN: not --crash %target-swift-frontend -enable-sil-opaque-values -emit-sil -O -module-name=test %s -Xllvm -sil-crash-on-pass=stack-protection > /dev/null
// RUN: not --crash %target-swift-frontend -enable-sil-opaque-values -emit-sil -O -module-name=test %s -Xllvm -sil-crash-on-pass=cond-fail-optimization -Xllvm -sil-print-before=xyz > /dev/null
// RUN: not --crash %target-swift-frontend -enable-sil-opaque-values -emit-sil -O -module-name=test %s -compiler-assertions -Xllvm -sil-crash-on-pass=cond-fail-optimization > /dev/null
// RUN: env SWIFT_DISABLE_SIL_PASS_CRASH_RERUN=1 not --crash %target-swift-frontend -enable-sil-opaque-values -emit-sil -O -module-name=test %s -Xllvm -sil-crash-on-pass=cond-fail-optimization > /dev/null
