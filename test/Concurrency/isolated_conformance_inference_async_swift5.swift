// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.1-abi-triple -swift-version 5 -enable-upcoming-feature InferIsolatedConformances %s

// REQUIRES: concurrency
// REQUIRES: swift_feature_InferIsolatedConformances

// In the Swift 5 language mode, an isolated 'async' witness doesn't isolate
// the conformance either, and using a conformance that is isolated for another
// reason is diagnosed with a warning.

protocol AsyncRequirement {
  func f() async -> Int
}

@MainActor
final class CAsyncWitness: AsyncRequirement {
  func f() async -> Int { 0 }
}

@MainActor
final class CSyncWitnessOfAsyncRequirement: AsyncRequirement {
  func f() -> Int { 0 }
}

nonisolated func testFromNonisolated(
  asyncWitness: CAsyncWitness, syncWitness: CSyncWitnessOfAsyncRequirement
) {
  let _: any AsyncRequirement = asyncWitness
  let _: any AsyncRequirement = syncWitness // expected-warning{{main actor-isolated conformance of 'CSyncWitnessOfAsyncRequirement' to 'AsyncRequirement' cannot be used in nonisolated context; this is an error in the Swift 6 language mode}}
}

// In Swift 5 mode, signature mismatches affecting cross-actor safety keep
// conformances isolated.

class NonSendableClass { }

// Callers can pass a non-Sendable closure through the requirement, even though
// the witness claims to take a Sendable one.
protocol ClosureRequirement {
  func run(_ body: @escaping () -> Void) async // expected-note{{expected sendability to match requirement here}}
}

@MainActor
final class CSendableClosureWitness: ClosureRequirement {
  var saved: (@Sendable () -> Void)?
  func run(_ body: @escaping @Sendable () -> Void) async { saved = body } // expected-warning{{sendability of function types in instance method 'run' does not match requirement in protocol 'ClosureRequirement'; this is an error in the Swift 6 language mode}}
}

// The requirement promises a 'sending' result, but the witness doesn't.
protocol SendingResultRequirement {
  func make() async -> sending NonSendableClass
}

@MainActor
final class CNonSendingResultWitness: SendingResultRequirement {
  let shared = NonSendableClass()
  func make() async -> NonSendableClass { shared }
}

nonisolated func testWitnessesThatDifferFromTheRequirement(
  sendableClosure: CSendableClosureWitness,
  nonSendingResult: CNonSendingResultWitness
) {
  let _: any ClosureRequirement = sendableClosure // expected-warning{{main actor-isolated conformance of 'CSendableClosureWitness' to 'ClosureRequirement' cannot be used in nonisolated context; this is an error in the Swift 6 language mode}}
  let _: any SendingResultRequirement = nonSendingResult // expected-warning{{main actor-isolated conformance of 'CNonSendingResultWitness' to 'SendingResultRequirement' cannot be used in nonisolated context; this is an error in the Swift 6 language mode}}
}

// The witness's result is less Sendable than the requirement's, and it is the
// witness's result that leaves the actor.
protocol SendableClosureResultRequirement {
  func make() async -> @Sendable () -> Void // expected-note{{expected sendability to match requirement here}}
}

@MainActor
final class CNonSendableClosureResultWitness: SendableClosureResultRequirement {
  var count = 0
  func make() async -> () -> Void { { self.count += 1 } } // expected-warning{{sendability of function types in instance method 'make()' does not match requirement in protocol 'SendableClosureResultRequirement'; this is an error in the Swift 6 language mode}}
}

protocol SendableClosurePropertyRequirement {
  var callback: @Sendable () -> Void { get async } // expected-note{{expected sendability to match requirement here}}
}

@MainActor
final class CNonSendableClosurePropertyWitness: SendableClosurePropertyRequirement {
  var callback: () -> Void { get async { { } } } // expected-warning{{sendability of function types in property 'callback' does not match requirement in protocol 'SendableClosurePropertyRequirement'; this is an error in the Swift 6 language mode}}
}

protocol SendableClosureSubscriptRequirement {
  subscript(_: Int) -> @Sendable () -> Void { get async } // expected-note{{expected sendability to match requirement here}}
}

@MainActor
final class CNonSendableClosureSubscriptWitness: SendableClosureSubscriptRequirement {
  subscript(_: Int) -> () -> Void { get async { { } } } // expected-warning{{sendability of function types in subscript 'subscript(_:)' does not match requirement in protocol 'SendableClosureSubscriptRequirement'; this is an error in the Swift 6 language mode}}
}

nonisolated func testWitnessResultsLessSendableThanTheRequirement(
  method: CNonSendableClosureResultWitness,
  property: CNonSendableClosurePropertyWitness,
  subscriptWitness: CNonSendableClosureSubscriptWitness
) {
  let _: any SendableClosureResultRequirement = method // expected-warning{{main actor-isolated conformance of 'CNonSendableClosureResultWitness' to 'SendableClosureResultRequirement' cannot be used in nonisolated context; this is an error in the Swift 6 language mode}}
  let _: any SendableClosurePropertyRequirement = property // expected-warning{{main actor-isolated conformance of 'CNonSendableClosurePropertyWitness' to 'SendableClosurePropertyRequirement' cannot be used in nonisolated context; this is an error in the Swift 6 language mode}}
  let _: any SendableClosureSubscriptRequirement = subscriptWitness // expected-warning{{main actor-isolated conformance of 'CNonSendableClosureSubscriptWitness' to 'SendableClosureSubscriptRequirement' cannot be used in nonisolated context; this is an error in the Swift 6 language mode}}
}

// An 'inout' argument comes back out of the actor with whatever the witness
// stored in it, which is less Sendable than the requirement's type here.
protocol SendableClosureInoutRequirement {
  func update(_ body: inout @Sendable () -> Void) async // expected-note{{expected sendability to match requirement here}}
}

@MainActor
final class CNonSendableClosureInoutWitness: SendableClosureInoutRequirement {
  var count = 0
  func update(_ body: inout () -> Void) async { body = { self.count += 1 } } // expected-warning{{sendability of function types in instance method 'update' does not match requirement in protocol 'SendableClosureInoutRequirement'; this is an error in the Swift 6 language mode}}
}

nonisolated func testInoutWitnessLessSendableThanTheRequirement(
  inoutWitness: CNonSendableClosureInoutWitness
) {
  let _: any SendableClosureInoutRequirement = inoutWitness // expected-warning{{main actor-isolated conformance of 'CNonSendableClosureInoutWitness' to 'SendableClosureInoutRequirement' cannot be used in nonisolated context; this is an error in the Swift 6 language mode}}
}
