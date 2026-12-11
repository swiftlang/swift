// REQUIRES: swift_swift_parser

// RUN: %empty-directory(%t)
// RUN: %host-build-swift -swift-version 5 -emit-library -o %t/%target-library-name(MacroDefinition) -module-name=MacroDefinition %S/Inputs/syntax_macro_definitions.swift -g -no-toolchain-stdlib-rpath
// RUN: %target-swift-frontend -swift-version 5 -emit-ir -load-plugin-library %t/%target-library-name(MacroDefinition) -primary-file %s -module-name MacroUser | %FileCheck %s

// The check that a closure passed to withoutActuallyEscaping did not escape
// names the location of the macro expansion which it is in, as #fileID, #line
// and #column do, and not a location in the expansion's buffer.

@freestanding(expression) macro stringify<T>(_ value: T) -> (T, String) = #externalMacro(module: "MacroDefinition", type: "StringifyMacro")

// CHECK-DAG: [[FILE:@"\.str\.49\.MacroUser/macro_expand_closure_escape_check\.swift"]] = {{.*}} c"MacroUser/macro_expand_closure_escape_check.swift\00"

// CHECK: call zeroext i1 @swift_isEscapingClosureAtFileLocation(ptr {{%.*}}, ptr [[FILE]], i32 49, i32 [[@LINE+2]], i32 10, i32 {{[0-9]+}})
func makeLetEscape() -> ((() -> ()) -> () -> (), String) {
  return #stringify({ (f: () -> ()) -> () -> () in
    return withoutActuallyEscaping(f) { return $0 }
  })
}
