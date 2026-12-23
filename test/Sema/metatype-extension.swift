// RUN: %target-typecheck-verify-swift -verify-additional-prefix noflag-
// RUN: %if swift_feature_ProtocolMetatypeExtensions %{ %target-typecheck-verify-swift -enable-experimental-feature ProtocolMetatypeExtensions -D FEATURE -verify-additional-prefix feature- %}
// RUN: %if swift_feature_ProtocolMetatypeExtensions %{ %target-swift-emit-silgen -enable-experimental-feature ProtocolMetatypeExtensions -D FEATURE -D SILGEN %s -o /dev/null %}

// Without the `ProtocolMetatypeExtensions` experimental feature, only a protocol
// marked @com may carry a protocol metatype extension; one written on a
// non-@com *protocol* is rejected.
//
// With the `ProtocolMetatypeExtensions` experimental feature, any protocol may
// have a protocol metatype extension. Its members are accessed on the protocol
// itself and are not inherited by conforming types or refining protocols.

#if !FEATURE
protocol P {}

extension P.Protocol { // expected-noflag-error {{protocol metatype extensions are reserved for COM, or can be enabled with '-enable-experimental-feature ProtocolMetatypeExtensions'}}
  var value: Int { 42 }
  func greet() -> String { "hello" }
}

// Refinement of a plain protocol is still not a COM interface.
protocol Q: P {}
extension Q.Protocol {} // expected-noflag-error {{protocol metatype extensions are reserved for COM, or can be enabled with '-enable-experimental-feature ProtocolMetatypeExtensions'}}

// `.Protocol` on a non-protocol type is not a protocol metatype at all, so
// it is rejected as an invalid metatype spelling before the COM-only rule
// is reached.
struct S {}
extension S.Protocol {} // expected-noflag-error {{cannot use 'Protocol' with non-protocol type 'S'}}

class C {}
extension C.Protocol {} // expected-noflag-error {{cannot use 'Protocol' with non-protocol type 'C'}}
#else
protocol Plugin {
  var name: String { get }
}

extension Plugin.Protocol {
  var searchPaths: [String] { ["/usr/lib/plugins"] }
  func describe() -> String { "plugins" }
  func identity<T>(_ value: T) -> T { value }
  func make() -> any Plugin { Builtin() }
}

struct Builtin: Plugin {
  var name: String { "builtin" }
}

func uses() {
  let _: [String] = Plugin.searchPaths
  let _: String = Plugin.describe()
  let _: Int = Plugin.identity(42)
  let _: any Plugin = Plugin.make()
  let _: String = (any Plugin).describe()

  // The protocol metatype is a value.
  let plugin = Plugin.self
  let _: String = plugin.describe()

  // Unapplied, as a function value.
  let describe: () -> String = Plugin.describe
  let make: () -> any Plugin = Plugin.make
  _ = (describe(), make())
}

#if !SILGEN
// Conforming types don't inherit the members.
func notInherited() {
  _ = Builtin.searchPaths // expected-feature-error@:15 {{type 'Builtin' has no member 'searchPaths'}}
}

// Refining protocols don't inherit them either.
protocol LoadablePlugin: Plugin {}

func notInheritedByRefinement() {
  _ = LoadablePlugin.searchPaths // expected-feature-error@:22 {{type 'any LoadablePlugin' has no member 'searchPaths'}}
}
#endif

// A protocol with associated types: `P.member` is not a use of the existential
// type `any P`, so it needs no `any`. `P.self` still does, as it does today.
protocol Container {
  associatedtype Element
  var first: Element? { get }
}

extension Container.Protocol {
  func describe() -> String { "containers" }
  func makeEmpty() -> any Container { EmptyContainer() }
}

struct EmptyContainer: Container {
  var first: Int? { nil }
}

func associatedTypes() {
  let _: String = Container.describe()
  let _: any Container = Container.makeEmpty()
  let describe: () -> String = Container.describe
  _ = describe()

  #if !SILGEN
  _ = Container.self // expected-feature-warning {{use of protocol 'Container' as a type must be written 'any Container'}}
  #endif
}

#if !SILGEN
// Members cannot reference `Self`; there is no conforming type.
extension Plugin.Protocol {
  func bad() -> Self { fatalError() } // expected-feature-error {{'Self' cannot be referenced in a protocol metatype extension}}
}

// `.Protocol` on a non-protocol is still rejected.
struct NotAProtocol {}
extension NotAProtocol.Protocol {} // expected-feature-error {{cannot use 'Protocol' with non-protocol type 'NotAProtocol'}}
#endif
#endif
