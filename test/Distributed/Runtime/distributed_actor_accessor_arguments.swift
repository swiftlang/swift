// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeCodableForDistributedTests.swiftmodule -module-name FakeCodableForDistributedTests -target %target-swift-5.7-abi-triple %S/../Inputs/FakeCodableForDistributedTests.swift
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// Same, but optimized
// RUN: %target-build-swift -O -module-name main -Xfrontend -enable-experimental-distributed -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out | %FileCheck %s

// Same, with opaque values
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -Xfrontend -enable-sil-opaque-values -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-opaque.out
// RUN: %target-codesign %t/a-opaque.out
// RUN: %target-run %t/a-opaque.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed

// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Distributed accessors whose body is emitted by SILGen: decoding the
// arguments, calling the target, initializing the result buffer, and
// destroying the decoded arguments when decoding fails.

import Distributed
import FakeDistributedActorSystems
import FakeCodableForDistributedTests

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

final class Tracked: Codable, @unchecked Sendable, CustomStringConvertible {
  nonisolated(unsafe) static var live = 0
  let id: Int
  init(_ id: Int) { self.id = id; Tracked.live += 1 }
  deinit { Tracked.live -= 1 }
  required init(from decoder: Decoder) throws { fatalError("not serialized") }
  func encode(to encoder: Encoder) throws { fatalError("not serialized") }
  var description: String { "Tracked(\(id))" }
}

// ==== ------------------------------------------------------------------------
// MARK: Decoding arguments and calling the target

struct Big: Codable, Sendable, CustomStringConvertible {
  var a: Tracked?
  var b: String
  var c: Int
  var d: Int
  var description: String { "Big(\(a.map(String.init(describing:)) ?? "nil"), \(b), \(c), \(d))" }
}

distributed actor Greeter {
  distributed func noArgs() {}
  distributed func trivial(_ x: Int, _ y: Bool) -> Int { y ? x : -x }
  distributed func guaranteed(_ a: Tracked, _ b: Tracked, _ x: Int) -> Int { a.id + b.id + x }
  // The runtime rejects `sending` parameters before calling the accessor,
  // so this only checks that nothing leaks either way.
  distributed func owned(_ a: sending Tracked, _ b: Tracked) -> Int { a.id + b.id }
  distributed func indirect(_ big: Big, _ t: Tracked) -> Big {
    // The roundtrip actor system keeps the last returned value alive, so
    // don't return a tracked value
    Big(a: nil, b: big.b + "!\(t.id)", c: big.c + 1, d: big.d + 1)
  }
  distributed func classResult(_ t: Tracked) -> Tracked { t }
  distributed func string(_ s: String) -> String { s + s }
  distributed func throwing(_ t: Tracked) throws -> Int { throw Boom() }

  // The accessor entry point binds `T` from the runtime's buffers
  distributed func generic<T: Codable & Sendable>(_ a: T, _ b: Tracked) -> Int { 2 }
}

struct Boom: Error, Codable {}

func attempt(_ name: String, _ system: FakeRoundtripActorSystem, failAt: Int?,
             _ body: (Greeter) async throws -> String) async {
  FakeInvocationDecoder.failDecodingArgumentAt = failAt
  var outcome: String
  do {
    let local = Greeter(actorSystem: system)
    outcome = try await body(try Greeter.resolve(id: local.id, using: system))
  } catch {
    outcome = "threw"
  }
  print("\(name) failAt=\(failAt.map(String.init) ?? "-") \(outcome) live=\(Tracked.live)")
}


func testBodies() async {
  let system = FakeRoundtripActorSystem()

  await attempt("noArgs", system, failAt: nil) { try await $0.noArgs(); return "()" }
  // CHECK: noArgs failAt=- () live=0
  await attempt("trivial", system, failAt: nil) { "\(try await $0.trivial(42, false))" }
  // CHECK: trivial failAt=- -42 live=0
  await attempt("string", system, failAt: nil) { try await $0.string("ab") }
  // CHECK: string failAt=- abab live=0

  for f in [nil, 0, 1, 2] as [Int?] {
    await attempt("guaranteed", system, failAt: f) { "\(try await $0.guaranteed(Tracked(1), Tracked(2), 42))" }
  }
  // CHECK: guaranteed failAt=- 45 live=0
  // CHECK: guaranteed failAt=0 threw live=0
  // CHECK: guaranteed failAt=1 threw live=0
  // CHECK: guaranteed failAt=2 threw live=0

  for f in [nil, 0, 1] as [Int?] {
    await attempt("owned", system, failAt: f) { "\(try await $0.owned(Tracked(1), Tracked(2)))" }
  }
  // CHECK: owned failAt=- {{3|threw}} live=0
  // CHECK: owned failAt=0 threw live=0
  // CHECK: owned failAt=1 threw live=0

  for f in [nil, 0, 1] as [Int?] {
    await attempt("indirect", system, failAt: f) {
      "\(try await $0.indirect(Big(a: Tracked(1), b: "x", c: 1, d: 2), Tracked(2)))"
    }
  }
  // CHECK: indirect failAt=- Big(nil, x!2, 2, 3) live=0
  // CHECK: indirect failAt=0 threw live=0
  // CHECK: indirect failAt=1 threw live=0

  await attempt("throwing", system, failAt: nil) { "\(try await $0.throwing(Tracked(1)))" }
  // CHECK: throwing failAt=- threw live=0

  // The roundtrip actor system keeps the returned value alive until the
  // next call returns
  await attempt("classResult", system, failAt: nil) { "\(try await $0.classResult(Tracked(7)))" }
  // CHECK: classResult failAt=- Tracked(7) live={{0|1}}

  for f in [nil, 1] as [Int?] {
    await attempt("generic", system, failAt: f) { "\(try await $0.generic(Tracked(1), Tracked(2)))" }
  }
  // CHECK: generic failAt=- 2 live=0
  // CHECK: generic failAt=1 threw live=0
}

// ==== ------------------------------------------------------------------------
// MARK: Cleanup when decoding an argument fails

// Arguments decoded before a failing decode must be destroyed, for guaranteed
// and for `sending` (+1, direct owned and indirect `@in`) parameters.

distributed actor CleanupGreeter {
  distributed func guaranteed(_ a: Tracked, _ b: Tracked, _ x: Int) -> Int { x }
  distributed func generic<T: Codable & Sendable>(_ a: T, _ b: T, _ c: Tracked) -> Int { 2 }
  distributed func owned(_ a: sending Tracked, _ b: Tracked) -> Int { 1 }
  distributed func genericSending<T: Codable & Sendable>(_ a: T, _ b: sending T, _ c: Tracked) -> Int { 2 }
}

func attemptCleanup(_ name: String, _ system: FakeRoundtripActorSystem, failAt: Int?,
             _ body: (CleanupGreeter) async throws -> Void) async {
  FakeInvocationDecoder.failDecodingArgumentAt = failAt
  var outcome = "ok"
  do {
    let local = CleanupGreeter(actorSystem: system)
    try await body(try CleanupGreeter.resolve(id: local.id, using: system))
  } catch {
    outcome = "threw"
  }
  FakeInvocationDecoder.failDecodingArgumentAt = nil
  print("\(name) failAt=\(failAt.map(String.init) ?? "-") \(outcome) live=\(Tracked.live)")
}


func testDecodeFailureCleanup() async {
  let system = FakeRoundtripActorSystem()
  for f in [nil, 0, 1, 2] as [Int?] {
    await attemptCleanup("guaranteed", system, failAt: f) { _ = try await $0.guaranteed(Tracked(1), Tracked(2), 42) }
  }
  // CHECK: guaranteed failAt=- ok live=0
  // CHECK: guaranteed failAt=0 threw live=0
  // CHECK: guaranteed failAt=1 threw live=0
  // CHECK: guaranteed failAt=2 threw live=0
  for f in [nil, 1, 2] as [Int?] {
    await attemptCleanup("generic", system, failAt: f) { _ = try await $0.generic(Tracked(1), Tracked(2), Tracked(3)) }
  }
  // CHECK: generic failAt=- ok live=0
  // CHECK: generic failAt=1 threw live=0
  // CHECK: generic failAt=2 threw live=0
  for f in [nil, 1] as [Int?] {
    await attemptCleanup("owned", system, failAt: f) { _ = try await $0.owned(Tracked(1), Tracked(2)) }
  }
  // CHECK: owned failAt=- {{ok|threw}} live=0
  // CHECK: owned failAt=1 {{ok|threw}} live=0
  for f in [nil, 1, 2] as [Int?] {
    await attemptCleanup("genericSending", system, failAt: f) { _ = try await $0.genericSending(Tracked(1), Tracked(2), Tracked(3)) }
  }
  // CHECK: genericSending failAt=- {{ok|threw}} live=0
  // CHECK: genericSending failAt=1 {{ok|threw}} live=0
  // CHECK: genericSending failAt=2 {{ok|threw}} live=0
}

// ==== ------------------------------------------------------------------------
// MARK: Parameters with an empty native schema

struct Empty: Codable, Sendable {}

// A parameter with an empty native schema must still be decoded, otherwise
// every following argument is read one slot off.

distributed actor EmptyGreeter {
  distributed func empty(_ e: Empty, _ x: Int) -> Int { x }
}


func testEmptyParameter() async throws {
  let system = FakeRoundtripActorSystem()
  let local = EmptyGreeter(actorSystem: system)
  let remote = try EmptyGreeter.resolve(id: local.id, using: system)
  print("RESULT: \(try await remote.empty(Empty(), 42))")
  // CHECK: RESULT: 42
}

@main struct Main {
  static func main() async throws {
    await testBodies()
    await testDecodeFailureCleanup()
    try await testEmptyParameter()
  }
}
