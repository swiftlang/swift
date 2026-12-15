// REQUIRES: swift_feature_CxxImplementation

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// RUN: %target-swift-frontend -emit-module -module-name Impl -I %t %t/Impl.swift \
// RUN:   -cxx-interoperability-mode=default -enable-experimental-feature CxxImplementation \
// RUN:   -emit-module-path %t/Impl.swiftmodule -emit-module-source-info-path %t/Impl.swiftsourceinfo
// RUN: %target-swift-symbolgraph-extract -module-name Impl -I %t -cxx-interoperability-mode=default \
// RUN:   -pretty-print -output-dir %t 2>&1 | %FileCheck %s --check-prefix=DIAGS --allow-empty
// RUN: %FileCheck %s --check-prefix=NAMESPACE --input-file %t/Impl@CxxDecls.symbols.json
// RUN: %FileCheck %s --check-prefix=STRUCT --input-file %t/Impl@CxxDecls.symbols.json

// Same as ImplementationSourceInfo.swift, for `@cxx @implementation` members
// of a C++ namespace and a C++ struct (#95237).

// DIAGS-NOT: error

// NAMESPACE:      "precise": "c:@N@NS@F@add#I#I#"
// NAMESPACE:      "location"
// NAMESPACE-NEXT:   "uri": "file://{{.*}}Impl.swift"
// NAMESPACE-NEXT:   "position"

// STRUCT:      "precise": "c:@S@Box@F@get#1"
// STRUCT:      "location"
// STRUCT-NEXT:   "uri": "file://{{.*}}Impl.swift"
// STRUCT-NEXT:   "position"

//--- module.modulemap
module CxxDecls {
  header "cxx_decls.h"
  requires cplusplus
}

//--- cxx_decls.h
namespace NS { int add(int a, int b); }
struct Box { int get() const; };

//--- Impl.swift
import CxxDecls

// Symbol graph lines are 0-based, so these are the lines of `add` and `get`.
extension NS {
  // NAMESPACE-NEXT: "line": [[@LINE]]
  @cxx @implementation public static func add(_ a: Int32, _ b: Int32) -> Int32 { a &+ b }
}

extension Box {
  // STRUCT-NEXT: "line": [[@LINE]]
  @unsafe @cxx @implementation public func get() -> Int32 { 0 }
}
