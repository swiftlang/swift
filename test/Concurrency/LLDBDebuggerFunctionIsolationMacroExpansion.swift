// REQUIRES: swift_swift_parser
// REQUIRES: concurrency

// RUN: %empty-directory(%t)
// RUN: %host-build-swift -swift-version 5 -emit-library -o %t/%target-library-name(MacroDefinition) -module-name=MacroDefinition %S/../Macros/Inputs/syntax_macro_definitions.swift -g -no-toolchain-stdlib-rpath
// RUN: %target-swift-frontend -target %target-swift-6.0-abi-triple -debugger-support %s -typecheck -verify -load-plugin-library %t/%target-library-name(MacroDefinition)

// #isolation inside the expansion of another macro, in an
// @LLDBDebuggerFunction body, is diagnosed in the expansion buffer of that
// macro. A `for await` loop inside such an expansion passes nil to
// next(isolation:) and is not diagnosed.

@freestanding(expression) macro stringify<T>(_ value: T) -> (T, String) = #externalMacro(module: "MacroDefinition", type: "StringifyMacro")

@LLDBDebuggerFunction
func lldb_expr_in_macro_expansion() {
  // expected-note@+4:7{{in expansion of macro 'stringify' here}}
  // expected-expansion@+3:7{{
  //   expected-error@1:2{{'#isolation' is not yet supported in debugger expressions}}
  // }}
  _ = #stringify(#isolation as (any Actor)?)
}

@LLDBDebuggerFunction
func lldb_expr_for_await_in_macro_expansion(_ stream: AsyncStream<Int>) {
  _ = #stringify(Task { for await _ in stream {} })
}
