// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.1-abi-triple -swift-version 6 -default-isolation MainActor %s

// REQUIRES: concurrency

@MainActor func onMain() { }

nonisolated
protocol P {
  func f()
}

@MainActor
protocol Q {
  func g()
}

// expected-note@+3{{turn data races into runtime errors with '@preconcurrency'}}
// expected-note@+2{{isolate this conformance to the main actor with '@MainActor'}}
// expected-error@+1{{conformance of 'CImplicitMainActorNonisolatedConformance' to protocol 'P' crosses into main actor-isolated code and can cause data races}}
class CImplicitMainActorNonisolatedConformance: nonisolated P {
  func f() { // expected-note{{main actor-isolated instance method 'f()' cannot satisfy nonisolated requirement}}
  // expected-note@-1{{mark instance method 'f()' 'nonisolated'}}{{3-3=nonisolated }}
    onMain() // okay, f is on @MainActor
  }
}


@MainActor
class CExplicitMainActor: P {
  func f() { } // okay! conformance above is isolated
}

class CImplicitMainActor: P {
  func f() { } // okay! conformance above is isolated
}

// If the protocol itself is isolated, don't do anything.
extension CExplicitMainActor: Q {
  func g() { }
}

extension CImplicitMainActor: Q {
  func g() { }
}

// expected-error@+3{{conformance of 'CNonIsolated' to protocol 'P' crosses into main actor-isolated code and can cause data races}}
// expected-note@+2{{turn data races into runtime errors with '@preconcurrency'}}
// expected-note@+1{{isolate this conformance to the main actor with '@MainActor'}}{{33-33=@MainActor }}
nonisolated class CNonIsolated: P {
  @MainActor func f() { } // expected-note{{main actor-isolated instance method 'f()' cannot satisfy nonisolated requirement}}
}

// Synthesized conformances
struct EquatableStruct: Equatable {
  var state: Int = 0
}

struct HashableStruct: Hashable {
  var state: Int = 0
}

enum RawRepresentableEnum: Int {
case one
case two
}

class CodableClass: Codable {
  var state: Int = 0
}

class OtherClass {
  var otherState: any Encodable.Type = CodableClass.self
}

struct Landmark: Codable {
  var name: String
  var foundingYear: Int
}

func acceptSendablePMeta<T: Sendable & P>(_: T.Type) { }
func acceptSendableQMeta<T: Sendable & Q>(_: T.Type) { }

nonisolated func testConformancesFromNonisolated() {
  let _: any P = CNonIsolated()
  let _: any P = CImplicitMainActorNonisolatedConformance()

  // Okay, these are nonisolated conformances.
  let _: any Q = CExplicitMainActor()
  let _: any Q = CImplicitMainActor()

  // Error, these are main-actor-isolated conformances
  let _: any P = CExplicitMainActor() // expected-error{{main actor-isolated conformance of 'CExplicitMainActor' to 'P' cannot be used in nonisolated context}}
  let _: any P = CImplicitMainActor() // expected-error{{main actor-isolated conformance of 'CImplicitMainActor' to 'P' cannot be used in nonisolated context}}


  let _: any Equatable.Type = EquatableStruct.self // expected-error{{main actor-isolated conformance of 'EquatableStruct' to 'Equatable' cannot be used in nonisolated context}}
  let _: any Hashable.Type = HashableStruct.self // expected-error{{main actor-isolated conformance of 'HashableStruct' to 'Hashable' cannot be used in nonisolated context}}
  let _: any RawRepresentable.Type = RawRepresentableEnum.self
  let _: any Encodable.Type = CodableClass.self // expected-error{{main actor-isolated conformance of 'CodableClass' to 'Encodable' cannot be used in nonisolated context}}
}

// A conformance implied by a conformance to a protocol that inherits
// 'SendableMetatype' is not inferred to be isolated.
nonisolated protocol SendableP: P, Sendable {}

nonisolated protocol RefinesP: P {}

// Conformance in an extension of a main actor-isolated type.
struct SExtension {}

extension SExtension: SendableP {
  // expected-error@-1 {{conformance of 'SExtension' to protocol 'P' crosses into main actor-isolated code and can cause data races}}
  // expected-note@-2 {{turn data races into runtime errors with '@preconcurrency'}}
  @MainActor func f() {}
  // expected-note@-1 {{main actor-isolated instance method 'f()' cannot satisfy nonisolated requirement}}
}

// Conformance in an extension of a 'nonisolated' type.
nonisolated struct SNonisolated {}

extension SNonisolated: SendableP {
  // expected-error@-1 {{conformance of 'SNonisolated' to protocol 'P' crosses into main actor-isolated code and can cause data races}}
  // expected-note@-2 {{turn data races into runtime errors with '@preconcurrency'}}
  @MainActor func f() {}
  // expected-note@-1 {{main actor-isolated instance method 'f()' cannot satisfy nonisolated requirement}}
}

// No 'Sendable' refinement: still inferred isolated.
struct SNoSendableRefinement {}

extension SNoSendableRefinement: RefinesP {
  @MainActor func f() {}
}

nonisolated func useP<T: P>(_: T.Type) {}

nonisolated func testImpliedConformancesFromNonisolated() {
  useP(SExtension.self)
  useP(SNonisolated.self)

  useP(SNoSendableRefinement.self)
  // expected-error@-1 {{main actor-isolated conformance of 'SNoSendableRefinement' to 'P' cannot be used in nonisolated context}}
}

// Conformances that are reached through another, nonisolated conformance
// (e.g., a conditional conformance of a standard library type) are checked too.
nonisolated func acceptEncodable<T: Encodable>(_: T.Type) { }

nonisolated func testNestedConformancesFromNonisolated(
    values: [EquatableStruct], value: EquatableStruct
) {
  acceptEncodable(CodableClass.self) // expected-error{{main actor-isolated conformance of 'CodableClass' to 'Encodable' cannot be used in nonisolated context}}
  acceptEncodable([CodableClass].self) // expected-error{{main actor-isolated conformance of 'CodableClass' to 'Encodable' cannot be used in nonisolated context}}
  acceptEncodable([String: [CodableClass]].self) // expected-error{{main actor-isolated conformance of 'CodableClass' to 'Encodable' cannot be used in nonisolated context}}
  _ = values.contains(value) // expected-error{{main actor-isolated conformance of 'EquatableStruct' to 'Equatable' cannot be used in nonisolated context}}
}

func testNestedConformancesFromMainActor(
    values: [EquatableStruct], value: EquatableStruct
) {
  acceptEncodable([CodableClass].self) // okay
  _ = values.contains(value) // okay
}
