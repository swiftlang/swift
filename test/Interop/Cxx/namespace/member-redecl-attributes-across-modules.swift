// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -I %t/Inputs \
// RUN:   %t/first-then-second.swift -cxx-interoperability-mode=default
// RUN: %target-swift-frontend -typecheck -verify -I %t/Inputs \
// RUN:   %t/second-then-first.swift -cxx-interoperability-mode=default

// A C++ namespace member redeclared in several Clang modules is imported with
// the attributes of every redeclaration, regardless of which module adds them,
// the order the modules are imported in, or whether the member is first
// imported by name or through a C++ signature that refers to it.

//--- Inputs/module.modulemap
module First {
  header "first.h"
  requires cplusplus
}
module Second {
  header "second.h"
  requires cplusplus
}

//--- Inputs/first.h
namespace ns {
using Alias = int;
using SignatureAlias = int;
inline SignatureAlias getSignatureAlias() { return 0; }
extern int variable;
int function();
struct Struct {
  int value;
};
enum class Enum : int { value };
template <class T> T functionTemplate(T t) { return t; }
} // namespace ns

//--- Inputs/second.h
namespace ns {
using Alias [[deprecated("alias")]] = int;
using SignatureAlias [[deprecated("signature alias")]] = int;
[[deprecated("variable")]] extern int variable;
[[deprecated("function")]] int function();
struct [[deprecated("struct")]] Struct;
enum class [[deprecated("enum")]] Enum : int;
template <class T> [[deprecated("function template")]] T functionTemplate(T t);
} // namespace ns

//--- first-then-second.swift
import First
import Second

func use(_: ns.Alias) {} // expected-warning {{'Alias' is deprecated: alias}}
func use(_: ns.Struct) {} // expected-warning {{'Struct' is deprecated: struct}}
func use(_: ns.Enum) {} // expected-warning {{'Enum' is deprecated: enum}}

func useMembers() {
  let _: CInt = ns.variable // expected-warning {{'variable' is deprecated: variable}}
  let _: CInt = ns.function() // expected-warning {{'function()' is deprecated: function}}
  let _: CInt = ns.functionTemplate(CInt(0)) // expected-warning {{'functionTemplate' is deprecated: function template}}
}

func useThroughSignature() {
  let value = ns.getSignatureAlias()
  let _: ns.SignatureAlias = value // expected-warning {{'SignatureAlias' is deprecated: signature alias}}
}

//--- second-then-first.swift
import Second
import First

func use(_: ns.Alias) {} // expected-warning {{'Alias' is deprecated: alias}}
func use(_: ns.Struct) {} // expected-warning {{'Struct' is deprecated: struct}}
func use(_: ns.Enum) {} // expected-warning {{'Enum' is deprecated: enum}}

func useMembers() {
  let _: CInt = ns.variable // expected-warning {{'variable' is deprecated: variable}}
  let _: CInt = ns.function() // expected-warning {{'function()' is deprecated: function}}
  let _: CInt = ns.functionTemplate(CInt(0)) // expected-warning {{'functionTemplate' is deprecated: function template}}
}

func useThroughSignature() {
  let value = ns.getSignatureAlias()
  let _: ns.SignatureAlias = value // expected-warning {{'SignatureAlias' is deprecated: signature alias}}
}
