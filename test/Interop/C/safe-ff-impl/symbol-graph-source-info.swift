// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// RUN: %target-swift-frontend -emit-module -module-name Impl -plugin-path %swift-plugin-dir -I %t \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl %t/Impl.swift \
// RUN:   -emit-module-path %t/Impl.swiftmodule -emit-module-source-info-path %t/Impl.swiftsourceinfo

// The peer that `_AddSafeFFImplPeer` generates is an ordinary
// `@c @implementation`, so reading its location from the .swiftsourceinfo
// must not cause a request cycle (#95237; see
// SymbolGraph/ClangImporter/ImplementationSourceInfo.swift). Run the tool with
// and without the feature: with it, finding the C declaration also checks the
// lookup results for `_SwiftifyImport` wrappers, which reads their locations.
// RUN: %empty-directory(%t/without-feature)
// RUN: %target-swift-symbolgraph-extract -module-name Impl -I %t -plugin-path %swift-plugin-dir \
// RUN:   -pretty-print -output-dir %t/without-feature 2>&1 | %FileCheck %s --check-prefix=DIAGS --allow-empty
// RUN: %FileCheck %s --input-file %t/without-feature/Impl.symbols.json
// RUN: %empty-directory(%t/with-feature)
// RUN: %target-swift-symbolgraph-extract -module-name Impl -I %t -plugin-path %swift-plugin-dir \
// RUN:   -Xfrontend -enable-experimental-feature -Xfrontend SafeForeignFunctionImpl \
// RUN:   -pretty-print -output-dir %t/with-feature 2>&1 | %FileCheck %s --check-prefix=DIAGS --allow-empty
// RUN: %FileCheck %s --input-file %t/with-feature/Impl.symbols.json

// DIAGS-NOT: error

// The safe function has a Swift USR (see usr.swift) and its location.
// CHECK:      "precise": "s:4Impl3fooys5Int32Vs4SpanVyADGF"
// CHECK-NOT:  "precise"
// CHECK:      "location"
// CHECK-NEXT:   "uri": "file://{{.*}}Impl.swift"
// CHECK-NEXT:   "position"

//--- module.modulemap
module CHeader {
  header "header.h"
}

//--- header.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __noescape __attribute__((__noescape__))

int foo(const int * _Nonnull __counted_by(n) __noescape x, int n);

//--- Impl.swift
import CHeader

// Symbol graph lines are 0-based, so this is the line of `foo`.
// CHECK-NEXT:   "line": [[@LINE]]
@c @implementation public func foo(_ x: Span<CInt>) -> CInt { 0 }
