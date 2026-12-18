// Each format has its own flag and path option, and both can be used at once.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Derived paths: each format gets its own extension.
// RUN: cd %t && %target-swift-frontend -typecheck -serialize-diagnostics -serialize-diagnostics-sarif main.swift
// RUN: c-index-test -read-diagnostics %t/main.dia 2>&1 | %FileCheck --implicit-check-not=helperUnused %s -check-prefix=DIA-MAIN
// RUN: %FileCheck --implicit-check-not=helperUnused --input-file=%t/main.sarif %s -check-prefix=SARIF-MAIN

// Explicit paths, in either spelling.
// RUN: %target-swift-frontend -typecheck -serialize-diagnostics-path %t/explicit.dia \
// RUN:   -serialize-diagnostics-sarif-path %t/explicit.sarif %t/main.swift
// RUN: c-index-test -read-diagnostics %t/explicit.dia 2>&1 | %FileCheck --implicit-check-not=helperUnused %s -check-prefix=DIA-MAIN
// RUN: %FileCheck --implicit-check-not=helperUnused --input-file=%t/explicit.sarif %s -check-prefix=SARIF-MAIN
// RUN: %target-swift-frontend -typecheck -serialize-diagnostics-path=%t/joined.dia \
// RUN:   -serialize-diagnostics-sarif-path=%t/joined.sarif %t/main.swift
// RUN: c-index-test -read-diagnostics %t/joined.dia 2>&1 | %FileCheck --implicit-check-not=helperUnused %s -check-prefix=DIA-MAIN
// RUN: %FileCheck --implicit-check-not=helperUnused --input-file=%t/joined.sarif %s -check-prefix=SARIF-MAIN

// A path for one format writes no log in the other.
// RUN: %empty-directory(%t/sarif-only)
// RUN: cp %t/main.swift %t/sarif-only/main.swift
// RUN: cd %t/sarif-only && %target-swift-frontend -typecheck -serialize-diagnostics-sarif-path only.sarif main.swift
// RUN: %FileCheck --implicit-check-not=helperUnused --input-file=%t/sarif-only/only.sarif %s -check-prefix=SARIF-MAIN
// RUN: test ! -f %t/sarif-only/main.dia
// RUN: %empty-directory(%t/dia-only)
// RUN: cp %t/main.swift %t/dia-only/main.swift
// RUN: cd %t/dia-only && %target-swift-frontend -typecheck -serialize-diagnostics-path only.dia main.swift
// RUN: c-index-test -read-diagnostics %t/dia-only/only.dia 2>&1 | %FileCheck --implicit-check-not=helperUnused %s -check-prefix=DIA-MAIN
// RUN: test ! -f %t/dia-only/main.sarif

// The binary flag alone writes no SARIF log.
// RUN: cd %t/dia-only && %target-swift-frontend -typecheck -serialize-diagnostics main.swift
// RUN: test -f %t/dia-only/main.dia
// RUN: test ! -f %t/dia-only/main.sarif

// In a batch, each option is given once per primary, in primary order.
// RUN: %target-swift-frontend -typecheck \
// RUN:   -primary-file %t/main.swift -serialize-diagnostics-path %t/batch-main.dia \
// RUN:     -serialize-diagnostics-sarif-path %t/batch-main.sarif \
// RUN:   -primary-file %t/helper.swift -serialize-diagnostics-path %t/batch-helper.dia \
// RUN:     -serialize-diagnostics-sarif-path %t/batch-helper.sarif
// RUN: c-index-test -read-diagnostics %t/batch-main.dia 2>&1 | %FileCheck --implicit-check-not=helperUnused %s -check-prefix=DIA-MAIN
// RUN: %FileCheck --implicit-check-not=helperUnused --input-file=%t/batch-main.sarif %s -check-prefix=SARIF-MAIN
// RUN: c-index-test -read-diagnostics %t/batch-helper.dia 2>&1 | %FileCheck --implicit-check-not=mainUnused %s -check-prefix=DIA-HELPER
// RUN: %FileCheck --implicit-check-not=mainUnused --input-file=%t/batch-helper.sarif %s -check-prefix=SARIF-HELPER

// In a batch, derived paths sit beside each primary's output.
// RUN: %target-swift-frontend -c -primary-file %t/main.swift -primary-file %t/helper.swift \
// RUN:   -o %t/derived-main.o -o %t/derived-helper.o -serialize-diagnostics -serialize-diagnostics-sarif
// RUN: c-index-test -read-diagnostics %t/derived-main.dia 2>&1 | %FileCheck --implicit-check-not=helperUnused %s -check-prefix=DIA-MAIN
// RUN: %FileCheck --implicit-check-not=helperUnused --input-file=%t/derived-main.sarif %s -check-prefix=SARIF-MAIN
// RUN: c-index-test -read-diagnostics %t/derived-helper.dia 2>&1 | %FileCheck --implicit-check-not=mainUnused %s -check-prefix=DIA-HELPER
// RUN: %FileCheck --implicit-check-not=mainUnused --input-file=%t/derived-helper.sarif %s -check-prefix=SARIF-HELPER

// A primary cut short by an error in another primary gets an empty log in each
// format.
// RUN: not %target-swift-frontend -typecheck \
// RUN:   -primary-file %t/bad.swift -serialize-diagnostics-path %t/bad.dia \
// RUN:     -serialize-diagnostics-sarif-path %t/bad.sarif \
// RUN:   -primary-file %t/helper.swift -serialize-diagnostics-path %t/cutshort.dia \
// RUN:     -serialize-diagnostics-sarif-path %t/cutshort.sarif
// RUN: test -e %t/cutshort.sarif -a ! -s %t/cutshort.sarif
// RUN: test -e %t/cutshort.dia -a ! -s %t/cutshort.dia
// RUN: %FileCheck --input-file=%t/bad.sarif %s -check-prefix=BAD
// RUN: c-index-test -read-diagnostics %t/bad.dia 2>&1 | %FileCheck %s -check-prefix=BAD
// BAD: cannot convert value of type 'String' to specified type 'Int'

// Whole-module: one log per format, holding every file's diagnostics.
// RUN: %target-swift-frontend -typecheck %t/main.swift %t/helper.swift \
// RUN:   -serialize-diagnostics-path %t/wmo.dia -serialize-diagnostics-sarif-path %t/wmo.sarif
// RUN: c-index-test -read-diagnostics %t/wmo.dia 2>&1 | %FileCheck %s -check-prefixes=DIA-MAIN-ANY,DIA-HELPER-ANY
// RUN: %FileCheck --input-file=%t/wmo.sarif %s -check-prefixes=SARIF-MAIN-ANY,SARIF-HELPER-ANY

// Multi-threaded whole-module: still one log per format for the module.
// RUN: %target-swift-frontend -c -num-threads 2 -module-name M %t/main.swift %t/helper.swift \
// RUN:   -o %t/mt-main.o -o %t/mt-helper.o \
// RUN:   -serialize-diagnostics-path %t/mt.dia -serialize-diagnostics-sarif-path %t/mt.sarif
// RUN: c-index-test -read-diagnostics %t/mt.dia 2>&1 | %FileCheck %s -check-prefixes=DIA-MAIN-ANY,DIA-HELPER-ANY
// RUN: %FileCheck --input-file=%t/mt.sarif %s -check-prefixes=SARIF-MAIN-ANY,SARIF-HELPER-ANY

// DIA-MAIN-ANY-DAG: warning: initialization of immutable value 'mainUnused' was never used
// DIA-HELPER-ANY-DAG: warning: initialization of immutable value 'helperUnused' was never used
// SARIF-MAIN-ANY-DAG: "text" : "initialization of immutable value 'mainUnused' was never used
// SARIF-HELPER-ANY-DAG: "text" : "initialization of immutable value 'helperUnused' was never used

// Emitting a module writes both logs.
// RUN: %target-swift-frontend -emit-module -module-name M %t/main.swift %t/helper.swift \
// RUN:   -emit-module-path %t/M.swiftmodule \
// RUN:   -serialize-diagnostics-path %t/emit-module.dia -serialize-diagnostics-sarif-path %t/emit-module.sarif
// RUN: c-index-test -read-diagnostics %t/emit-module.dia 2>&1 | %FileCheck %s -check-prefixes=DIA-MAIN-ANY,DIA-HELPER-ANY
// RUN: %FileCheck --input-file=%t/emit-module.sarif %s -check-prefixes=SARIF-MAIN-ANY,SARIF-HELPER-ANY

// Emitting a PCH writes both logs.
// RUN: not %target-swift-frontend -emit-pch -enable-objc-interop -o %t/header.pch \
// RUN:   %S/Inputs/sarif-diagnostics-bridging-header.h \
// RUN:   -serialize-diagnostics-path %t/pch.dia -serialize-diagnostics-sarif-path %t/pch.sarif
// RUN: c-index-test -read-diagnostics %t/pch.dia 2>&1 | %FileCheck %s -check-prefix=PCH-DIA
// RUN: %FileCheck --input-file=%t/pch.sarif %s -check-prefix=PCH-SARIF
// PCH-DIA: sarif-diagnostics-bridging-header.h:{{[0-9]+}}:{{[0-9]+}}: {{warning|error}}:
// PCH-SARIF: "uri" : "file:///{{.*}}sarif-diagnostics-bridging-header.h"

// Compiling a module from its interface writes both logs.
// RUN: not %target-swift-frontend -compile-module-from-interface -module-name Bad \
// RUN:   -o %t/Bad.swiftmodule %t/Bad.swiftinterface \
// RUN:   -serialize-diagnostics-path %t/interface.dia -serialize-diagnostics-sarif-path %t/interface.sarif
// RUN: c-index-test -read-diagnostics %t/interface.dia 2>&1 | %FileCheck %s -check-prefix=INTERFACE
// RUN: %FileCheck --input-file=%t/interface.sarif %s -check-prefix=INTERFACE
// INTERFACE: cannot find type 'DoesNotExist' in scope

// A SARIF path count that does not match the primaries is an error.
// RUN: not %target-swift-frontend -typecheck \
// RUN:   -primary-file %t/main.swift -primary-file %t/helper.swift \
// RUN:   -serialize-diagnostics-sarif-path %t/one.sarif 2>&1 | %FileCheck %s -check-prefix=COUNT
// COUNT: error: wrong number of '-serialize-diagnostics-sarif-path' arguments (expected 2, got 1)

// A supplementary output file map names both logs for each primary.
// RUN: echo "{\"%/t/main.swift\": {\"diagnostics\": \"%/t/map-main.dia\", \"sarif-diagnostics\": \"%/t/map-main.sarif\"}, \"%/t/helper.swift\": {\"diagnostics\": \"%/t/map-helper.dia\", \"sarif-diagnostics\": \"%/t/map-helper.sarif\"}}" > %t/map.json
// RUN: %target-swift-frontend -typecheck \
// RUN:   -primary-file %/t/main.swift -primary-file %/t/helper.swift \
// RUN:   -supplementary-output-file-map %t/map.json
// RUN: c-index-test -read-diagnostics %t/map-main.dia 2>&1 | %FileCheck --implicit-check-not=helperUnused %s -check-prefix=DIA-MAIN
// RUN: %FileCheck --implicit-check-not=helperUnused --input-file=%t/map-main.sarif %s -check-prefix=SARIF-MAIN
// RUN: c-index-test -read-diagnostics %t/map-helper.dia 2>&1 | %FileCheck --implicit-check-not=mainUnused %s -check-prefix=DIA-HELPER
// RUN: %FileCheck --implicit-check-not=mainUnused --input-file=%t/map-helper.sarif %s -check-prefix=SARIF-HELPER

// The SARIF path option cannot be combined with a supplementary output file map.
// RUN: not %target-swift-frontend -typecheck -primary-file %/t/main.swift \
// RUN:   -supplementary-output-file-map %t/map.json -serialize-diagnostics-sarif-path %t/conflict.sarif 2>&1 \
// RUN:   | %FileCheck %s -check-prefix=MAP-CONFLICT
// MAP-CONFLICT: error: cannot have '-serialize-diagnostics-sarif-path' with '-supplementary-output-file-map'

// DIA-MAIN: main.swift:{{[0-9]+}}:{{[0-9]+}}: warning: initialization of immutable value 'mainUnused' was never used
// SARIF-MAIN: "text" : "initialization of immutable value 'mainUnused' was never used
// DIA-HELPER: helper.swift:{{[0-9]+}}:{{[0-9]+}}: warning: initialization of immutable value 'helperUnused' was never used
// SARIF-HELPER: "text" : "initialization of immutable value 'helperUnused' was never used

// The dependency scanner writes both logs.
// RUN: %swift-scan-test -action scan_dependency -- %target-swift-frontend -parse-stdlib %t/scan.swift \
// RUN:   -serialize-diagnostics-path %t/scan.dia -serialize-diagnostics-sarif-path %t/scan.sarif
// RUN: c-index-test -read-diagnostics %t/scan.dia 2>&1 | %FileCheck %s -check-prefix=SCAN-DIA
// RUN: %FileCheck --input-file=%t/scan.sarif %s -check-prefix=SCAN-SARIF
// SCAN-DIA: scan.swift:1:8: error: unable to resolve module dependency: 'DoesNotExist'
// SCAN-SARIF: "text" : "unable to resolve module dependency: 'DoesNotExist'

// A scan run directly by the frontend writes both logs too.
// RUN: not %target-swift-frontend -scan-dependencies -parse-stdlib %t/scan.swift \
// RUN:   -serialize-diagnostics-path %t/direct-scan.dia -serialize-diagnostics-sarif-path %t/direct-scan.sarif
// RUN: c-index-test -read-diagnostics %t/direct-scan.dia 2>&1 | %FileCheck %s -check-prefix=SCAN-DIA
// RUN: %FileCheck --input-file=%t/direct-scan.sarif %s -check-prefix=SCAN-SARIF

// REQUIRES: swift_sarif

//--- main.swift
func mainFunction() { let mainUnused = 1 }

//--- helper.swift
func helperFunction() { let helperUnused = 1 }

//--- scan.swift
import DoesNotExist

//--- bad.swift
let bad: Int = "oops"

//--- Bad.swiftinterface
// swift-interface-format-version: 1.0
// swift-module-flags: -module-name Bad
public func f(_ value: DoesNotExist)
