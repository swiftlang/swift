// RUN: rm -f %t.*

// Test swift executable
// RUN: %target-swift-frontend -typecheck -serialize-diagnostics-path %t.dia %s -verify
// RUN: c-index-test -read-diagnostics %t.dia > %t.deserialized_diagnostics.txt 2>&1
// RUN: %FileCheck --input-file=%t.deserialized_diagnostics.txt %s --check-prefixes=CHECK,%if parser_astgen %{ASTGEN%} %else %{CPARSER%}

var x = 1 x = 2   // expected-cparser-error {{consecutive statements on a line must be separated by ';'}} {{10-10=;}} expected-astgen-error {{consecutive statements on a line must be separated by newline or ';'}} expected-astgen-note {{insert newline}} {{10-10= \n}} expected-astgen-note {{insert ';'}} {{10-11=; }}
// CPARSER: {{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-1]]:10: error: consecutive statements on a line must be separated by ';' [] []
// ASTGEN: {{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-2]]:10: error: consecutive statements on a line must be separated by newline or ';' [] []
// ASTGEN-NEXT: Range: {{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-3]]:11 {{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-3]]:11
// ASTGEN-NEXT: Number FIXITs = 0
// ASTGEN-NEXT: +-{{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-5]]:10: note: insert newline [] []
// ASTGEN-NEXT: Number FIXITs = 1
// ASTGEN-NEXT: +-FIXIT: ({{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-7]]:10 - {{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-7]]:10): " 
// ASTGEN-NEXT: "
// ASTGEN-NEXT: +-{{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-9]]:10: note: insert ';' [] []
// ASTGEN-NEXT: Number FIXITs = 1
// ASTGEN-NEXT: +-FIXIT: ({{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-11]]:10 - {{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-11]]:11): "; "
// CPARSER-NEXT: Number FIXITs = 1
// CPARSER-NEXT: FIXIT: ({{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-13]]:10 - {{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-13]]:10): ";"

var z : Int       // expected-note 2 {{previously declared here}}
var z : Int       // expected-error {{invalid redeclaration}}
// CHECK-NEXT: {{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-1]]:5: error: invalid redeclaration of 'z' [] []
// CHECK-NEXT: Number FIXITs = 0
// CHECK-NEXT: +-{{.*[/\\]}}serialized-diagnostics.swift:[[@LINE-4]]:5: note: 'z' previously declared here [] []
// CHECK-NEXT: Number FIXITs = 0

#sourceLocation(file: "fake-file.swuft", line: 4)
var z : Int // expected-error {{invalid redeclaration of 'z'}}
// CHECK-NEXT: {{^}}fake-file.swuft:4:5: error: invalid redeclaration of 'z' [] []
// CHECK-NEXT: Number FIXITs = 0
// CHECK-NEXT: +-{{.*[/\\]}}serialized-diagnostics.swift:{{[0-9]+}}:5: note: 'z' previously declared here [] []
// CHECK-NEXT: Number FIXITs = 0

// CHECK-NEXT: Number of diagnostics: 3
