// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/src)
// RUN: split-file %s %t/src

/// Usable async witnesses keep inferred conformances nonisolated across modules.
// RUN: %target-swift-frontend -emit-module %t/src/Lib.swift -module-name Lib \
// RUN:   -target %target-swift-5.1-abi-triple -swift-version 6 \
// RUN:   -enable-upcoming-feature InferIsolatedConformances \
// RUN:   -emit-module-path %t/Lib.swiftmodule
// RUN: %target-swift-frontend -typecheck -verify %t/src/Client.swift -I %t \
// RUN:   -target %target-swift-5.1-abi-triple -swift-version 6 \
// RUN:   -enable-upcoming-feature InferIsolatedConformances

/// The same, with a resilient library.
// RUN: %empty-directory(%t/resilient)
// RUN: %target-swift-frontend -emit-module %t/src/Lib.swift -module-name Lib \
// RUN:   -target %target-swift-5.1-abi-triple -swift-version 6 \
// RUN:   -enable-upcoming-feature InferIsolatedConformances \
// RUN:   -enable-library-evolution \
// RUN:   -emit-module-path %t/resilient/Lib.swiftmodule
// RUN: %target-swift-frontend -typecheck -verify %t/src/Client.swift \
// RUN:   -I %t/resilient -target %target-swift-5.1-abi-triple -swift-version 6 \
// RUN:   -enable-upcoming-feature InferIsolatedConformances

// REQUIRES: concurrency
// REQUIRES: swift_feature_InferIsolatedConformances

//--- Lib.swift
public class NonSendableClass { }

public protocol ElementRequirement {
  associatedtype Element
  func get() async -> Element
}

// The witness's result is the conforming type's generic parameter.
@MainActor
public final class CGenericWitness<U: Sendable>: ElementRequirement {
  let value: U
  public init(_ value: U) { self.value = value }
  public func get() async -> U { value }
}

public protocol EchoRequirement {
  func echo<T: Sendable>(_: T) async -> T
}

// The witness is generic, and doesn't need 'T: Sendable' itself.
@MainActor
public final class CUnconstrainedEchoWitness: EchoRequirement {
  public init() { }
  public func echo<T>(_ value: T) async -> T { value }
}

public protocol InoutRequirement {
  func update<T: Sendable>(_: inout T) async
}

// What the witness stores into the 'inout' argument has the requirement's 'T'.
@MainActor
public final class CUnconstrainedInoutWitness: InoutRequirement {
  public init() { }
  public func update<T>(_: inout T) async { }
}

public protocol MakeRequirement {
  func make() async -> Self
}

extension MakeRequirement {
  @MainActor public func make() async -> Self { self }
}

// The protocol extension's witness is called with a covariant 'Self'.
@MainActor
open class CCovariantSelfWitness: MakeRequirement {
  public init() { }
}

public protocol SendingSubscriptRequirement {
  subscript(_: Int) -> sending NonSendableClass { get async }
}

// The witness's result isn't Sendable, but it is 'sending'.
@MainActor
public final class CSendingSubscriptWitness: SendingSubscriptRequirement {
  public init() { }
  public subscript(_: Int) -> sending NonSendableClass {
    get async { NonSendableClass() }
  }
}

// These are still isolated.
@MainActor
public final class CNonSendableResultWitness: ElementRequirement {
  public init() { }
  public func get() async -> NonSendableClass { NonSendableClass() }
}

@MainActor
public final class CUnconstrainedGenericWitness<U>: ElementRequirement {
  let value: U
  public init(_ value: U) { self.value = value }
  public func get() async -> U { value }
}

//--- Client.swift
import Lib

nonisolated func testImportedAsyncWitnesses(
  generic: CGenericWitness<Int>, echo: CUnconstrainedEchoWitness,
  inoutWitness: CUnconstrainedInoutWitness,
  covariantSelf: CCovariantSelfWitness,
  sendingSubscript: CSendingSubscriptWitness,
  nonSendableResult: CNonSendableResultWitness,
  unconstrainedGeneric: CUnconstrainedGenericWitness<Int>
) {
  let _: any ElementRequirement = generic
  let _: any EchoRequirement = echo
  let _: any InoutRequirement = inoutWitness
  let _: any MakeRequirement = covariantSelf

  // FIXME: This is nonisolated in 'Lib', but a deserialized subscript loses its
  // 'sending' result, which callers also see as a non-Sendable result.
  let _: any SendingSubscriptRequirement = sendingSubscript // expected-error{{main actor-isolated conformance of 'CSendingSubscriptWitness' to 'SendingSubscriptRequirement' cannot be used in nonisolated context}}

  let _: any ElementRequirement = nonSendableResult // expected-error{{main actor-isolated conformance of 'CNonSendableResultWitness' to 'ElementRequirement' cannot be used in nonisolated context}}
  let _: any ElementRequirement = unconstrainedGeneric // expected-error{{main actor-isolated conformance of 'CUnconstrainedGenericWitness<Int>' to 'ElementRequirement' cannot be used in nonisolated context}}
}
