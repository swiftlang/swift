// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// RUN: %target-swift-frontend -emit-module -module-name Impl -I %t %t/Impl.swift \
// RUN:   -emit-module-path %t/Impl.swiftmodule -emit-module-source-info-path %t/Impl.swiftsourceinfo
// RUN: %target-swift-symbolgraph-extract -module-name Impl -I %t -pretty-print -output-dir %t 2>&1 \
// RUN:   | %FileCheck %s --check-prefix=DIAGS --allow-empty
// RUN: %FileCheck %s --input-file %t/Impl.symbols.json

// An `@implementation` function's location comes from its module's
// .swiftsourceinfo, which is keyed by USR. Its USR is the USR of the C
// declaration it implements. So finding that C declaration must not need the
// function's location, or there's a cycle (#95237).

// DIAGS-NOT: error

// CHECK:      "precise": "c:@F@add"
// CHECK:      "location"
// CHECK-NEXT:   "uri": "file://{{.*}}Impl.swift"
// CHECK-NEXT:   "position"

//--- module.modulemap
module CDecls {
  header "decls.h"
}

//--- decls.h
int add(int a, int b);

//--- Impl.swift
import CDecls

// Symbol graph lines are 0-based, so this is the line of `add`.
// CHECK-NEXT:   "line": [[@LINE]]
@c @implementation public func add(_ a: CInt, _ b: CInt) -> CInt { a + b }
