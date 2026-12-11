// RUN: %target-run-simple-swift(-swift-version 6 -target %target-swift-5.9-abi-triple -parse-as-library) | %FileCheck %s
// RUN: %target-run-simple-swift(-swift-version 6 -target %target-swift-5.9-abi-triple -parse-as-library -O) | %FileCheck %s
// RUN: %target-run-simple-swift(-swift-version 6 -target %target-swift-5.9-abi-triple -parse-as-library -enable-upcoming-feature NonisolatedNonsendingByDefault -D DEFAULTED) | %FileCheck %s
// RUN: %target-run-simple-swift(-swift-version 6 -target %target-swift-5.9-abi-triple -parse-as-library -enable-upcoming-feature NonisolatedNonsendingByDefault -D DEFAULTED -O) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: concurrency_runtime
// REQUIRES: swift_feature_NonisolatedNonsendingByDefault

// UNSUPPORTED: back_deployment_runtime
// UNSUPPORTED: freestanding

protocol ClientProtocol: Actor {
  func updates() async -> Int
}

#if DEFAULTED
actor Client: ClientProtocol {
  nonisolated func updates() async -> Int {
    preconditionIsolated()
    return 42
  }
}
#else
actor Client: ClientProtocol {
  nonisolated(nonsending) func updates() async -> Int {
    preconditionIsolated()
    return 42
  }
}
#endif

actor SomeActor {}

protocol IsolatedParamP: Sendable {
  func isolatedParam(_ a: isolated SomeActor) async -> Int
  func consumingIsolatedParam(_ a: consuming isolated SomeActor) async -> Int
}

struct IsolatedParamWitness: IsolatedParamP {
  nonisolated(nonsending) func isolatedParam(_ a: SomeActor) async -> Int {
    a.preconditionIsolated()
    return 1
  }

  nonisolated(nonsending) func consumingIsolatedParam(_ a: consuming SomeActor) async -> Int {
    a.preconditionIsolated()
    return 2
  }
}

func callThroughExistential(_ c: any ClientProtocol) async -> Int {
  await c.updates()
}

func callThroughGeneric<C: ClientProtocol>(_ c: C) async -> Int {
  await c.updates()
}

func callIsolatedParams(_ p: any IsolatedParamP, _ a: SomeActor) async -> (Int, Int) {
  (await p.isolatedParam(a), await p.consumingIsolatedParam(a))
}

@main struct Main {
  static func main() async {
    let c = Client()

    // CHECK: existential: 42
    print("existential: \(await callThroughExistential(c))")

    // CHECK: generic: 42
    print("generic: \(await callThroughGeneric(c))")

    // CHECK: isolated params: (1, 2)
    print("isolated params: \(await callIsolatedParams(IsolatedParamWitness(), SomeActor()))")
  }
}
