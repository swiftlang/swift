// REQUIRES: swift_swift_parser

/// Test attached macros inhabiting the body role only expand Body when it
/// applies. Test that an inapplicable body role macro is diagnosed.

// RUN: %empty-directory(%t)
// RUN: %host-build-swift -emit-library -o %t/%target-library-name(MacroDefinition) -module-name=MacroDefinition %S/Inputs/syntax_macro_definitions.swift
// RUN: %target-typecheck-verify-swift -load-plugin-library %t/%target-library-name(MacroDefinition) -parse-as-library -DTEST_DIAGNOSTICS

// Assert that the body role was expanded only 3 times.
// RUN: %target-swift-frontend -emit-silgen -o /dev/null -load-plugin-library %t/%target-library-name(MacroDefinition) -parse-as-library %s -dump-macro-expansions 2> %t/expansions.txt
// RUN: %FileCheck %s < %t/expansions.txt
// RUN: grep '^@__swiftmacro_.*Mb_\.swift' %t/expansions.txt | count 3

@attached(body)
@attached(peer)
macro BodyAndPeer() =
  #externalMacro(module: "MacroDefinition", type: "BodyAndPeerMacro")

struct S {
  // Body: ✗ Peer: ✓
  @BodyAndPeer
  var storedVar = 1

  // Explicit get should have body macros attached to the getter, not the decl.
  // Body: ✗ Peer: ✓
  @BodyAndPeer
  var explicitGet: Int { get { 1 } }

  // Body: ✗ Peer: ✓
  @BodyAndPeer
  var withObservers = 1 { didSet {} }

  // Body: ✓ Peer: ✓
  @BodyAndPeer
  func method() {}

  // Body: ✓ Peer: ✓
  @BodyAndPeer
  var computed: Int { 0 }
}

// Body: ✗ Peer: ✓
@BodyAndPeer
let storedLet = 1

// Body: ✓ Peer: ✓
@BodyAndPeer
func global() {}

// "Mb_" is the mangled role tag of a body macro.
// CHECK-DAG: @__swiftmacro_{{.*}}method{{.*}}Mb_.swift
// CHECK-DAG: @__swiftmacro_{{.*}}computed{{.*}}Mb_.swift
// CHECK-DAG: @__swiftmacro_{{.*}}global{{.*}}Mb_.swift

#if TEST_DIAGNOSTICS
// No role applies to a parameter.
func parameter(
  // expected-error@+2 {{'peer' macro cannot be attached to parameter ('x')}}
  // expected-error@+1 {{'body' macro cannot be attached to parameter ('x')}}
  @BodyAndPeer x: Int
) {}
#endif
