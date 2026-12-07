// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeCodableForDistributedTests.swiftmodule -module-name FakeCodableForDistributedTests -target %target-swift-5.7-abi-triple %S/../Inputs/FakeCodableForDistributedTests.swift
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -Xfrontend -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// Same, but optimized
// RUN: %target-build-swift -O -module-name main -Xfrontend -enable-experimental-distributed -Xfrontend -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out | %FileCheck %s

// Same, with opaque values
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -Xfrontend -enable-distributed-silgen-accessors -Xfrontend -enable-sil-opaque-values -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-opaque.out
// RUN: %target-codesign %t/a-opaque.out
// RUN: %target-run %t/a-opaque.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed

// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Distributed accessors whose body is emitted by SILGen
// (-enable-distributed-silgen-accessors) decode the arguments, call the target
// and initialize the result buffer, and destroy the decoded arguments when
// decoding fails.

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

@main struct Main {
  static func main() async {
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
}
