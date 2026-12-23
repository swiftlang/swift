// REQUIRES: swift_swift_parser

// Tests expansion semantics specified in SE-0389: An attached macro is valid
// so long as any one of its possibly many roles applies.

// RUN: %empty-directory(%t)
// RUN: %host-build-swift -emit-library -o %t/%target-library-name(MacroDefinition) -module-name=MacroDefinition %S/Inputs/syntax_macro_definitions.swift
// RUN: %target-typecheck-verify-swift -load-plugin-library %t/%target-library-name(MacroDefinition) -parse-as-library

protocol MultiRoleMarker {}

@attached(member, names: named(memberOfNominal))
@attached(memberAttribute)
@attached(extension, conformances: MultiRoleMarker)
@attached(peer, names: prefixed(peerOf_))
macro MultiRole() =
  #externalMacro(module: "MacroDefinition", type: "MultiRolePeerMacro")

// MARK: Peer role applies
@MultiRole
func globalFunction() {}

@MultiRole
let globalValue = 1

struct Container {
  @MultiRole
  let property = 2

  @MultiRole
  func method() {}
}

enum Sample {
  @MultiRole
  case value
}

// Check expanded members exist
func usePeers() {
  _ = peerOf_globalFunction()
  _ = peerOf_globalValue()
  _ = Container().peerOf_property()
  _ = Container().peerOf_method()
  _ = Sample.value.peerOf_value()
}

// MARK: All roles apply

@MultiRole
struct Nominal {}

func useNominal() {
  _ = Nominal.memberOfNominal
  let _: any MultiRoleMarker = Nominal()
  _ = peerOf_Nominal()
}

// MARK: No roles apply
func parameter(
  // expected-error@+4 {{'peer' macro cannot be attached to parameter ('x')}}
  // expected-error@+3 {{'extension' macro cannot be attached to parameter ('x')}}
  // expected-error@+2 {{'memberAttribute' macro cannot be attached to parameter ('x')}}
  // expected-error@+1 {{'member' macro cannot be attached to parameter ('x')}}
  @MultiRole x: Int
) {}

// Reuse the MultiRolePeerMacro macro for convenience but don't declare a peer role
@attached(member, names: named(memberOfNominal))
@attached(memberAttribute)
@attached(extension, conformances: MultiRoleMarker)
macro NoPeer() =
  #externalMacro(module: "MacroDefinition", type: "MultiRolePeerMacro")

// expected-error@+3 {{'extension' macro cannot be attached to global function ('noRoleApplies')}}
// expected-error@+2 {{'memberAttribute' macro cannot be attached to global function ('noRoleApplies')}}
// expected-error@+1 {{'member' macro cannot be attached to global function ('noRoleApplies')}}
@NoPeer func noRoleApplies() {}

// A macro in an '@abi' attribute is attached to a declaration that provides no
// API. It cannot be expanded there, whatever roles it has.
struct ABIAttrWithMultiRoleMacro {
  // expected-error@+1 {{macro 'MultiRole()' cannot be expanded in '@abi' attribute}}
  @abi(@MultiRole func fn() -> Int)
  func fn() -> Int { 0 }
}
