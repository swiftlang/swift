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
