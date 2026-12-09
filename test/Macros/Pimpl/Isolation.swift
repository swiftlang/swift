// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro
// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: concurrency_runtime
// UNSUPPORTED: back_deployment_runtime

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// DEFINE: %{flags} = %{pimpl} -parse-as-library -swift-version 6 -default-isolation MainActor \
// DEFINE:   -target %target-swift-6.1-abi-triple
// RUN: %target-swift-frontend %s %{flags} -emit-sil -strict-memory-safety -verify -o /dev/null
// RUN: %target-run-simple-swift(%{flags}) | %FileCheck %s
// RUN: %target-run-simple-swift(%{flags} -O) | %FileCheck %s

// Owners isolated to an actor; every class here is main-actor isolated. The
// storage is freed in an `isolated deinit`, or in a nonisolated one with a
// `nonisolated(unsafe)` pointer. The first run emits SIL, where a nonisolated
// `deinit` reading an isolated pointer is diagnosed.

nonisolated(unsafe) var live = 0

/// Counts the live storage.
nonisolated final class Tracker {
  init() { unsafe live += 1 }
  deinit { unsafe live -= 1 }
}

/// Main actor-isolated: `allocatePimpl` stays isolated.
func makeTitle() -> String { "?" }

@safe final class View {
  var pImpl: UnsafeMutableRawPointer?
  init() { unsafe pImpl = Self.allocatePimpl() }
  isolated deinit { unsafe Self.destroyPimpl(pImpl) }
}

@Pimpl
extension View {
  var title: String = makeTitle()
  var tracker: Tracker = Tracker()
}

@safe final class UncheckedView {
  nonisolated(unsafe) var pImpl: UnsafeMutableRawPointer?
  init() { unsafe pImpl = Self.allocatePimpl() }
  deinit { unsafe Self.destroyPimpl(pImpl) }
}

@Pimpl
extension UncheckedView {
  var title: String = makeTitle()
  var tracker: Tracker = Tracker()
}

/// An actor's static methods are nonisolated, so a synchronous initializer
/// can use `allocatePimpl`.
@safe actor Counter {
  var pImpl: UnsafeMutableRawPointer?
  init() { unsafe pImpl = Self.allocatePimpl() }
  isolated deinit { unsafe Self.destroyPimpl(pImpl) }
  func bump() -> Int {
    count += 1
    return count
  }
}

@Pimpl
extension Counter {
  var count: Int = 0
  var tracker: Tracker = Tracker()
}

@safe actor UncheckedCounter {
  nonisolated(unsafe) var pImpl: UnsafeMutableRawPointer?
  init() { unsafe pImpl = Self.allocatePimpl() }
  deinit { unsafe Self.destroyPimpl(pImpl) }
  func bump() -> Int {
    count += 1
    return count
  }
}

@Pimpl
extension UncheckedCounter {
  var count: Int = 0
  var tracker: Tracker = Tracker()
}

/// An isolated deinit may run after the last release returns.
func waitForStorage() async {
  var tries = 0
  while unsafe live > 0, tries < 5000 {
    try? await Task.sleep(nanoseconds: 1_000_000)
    tries += 1
  }
}

@main struct Main {
  static func main() async {
    do {
      let view = View()
      view.title += "!"
      print("view: \(view.title) \(unsafe live)")
    }
    await waitForStorage()
    print("after view: \(unsafe live)")
    // CHECK: view: ?! 1
    // CHECK-NEXT: after view: 0

    do {
      let view = UncheckedView()
      view.title += "!"
      print("unchecked view: \(view.title) \(unsafe live)")
    }
    print("after unchecked view: \(unsafe live)")
    // CHECK-NEXT: unchecked view: ?! 1
    // CHECK-NEXT: after unchecked view: 0

    do {
      let counter = Counter()
      print("counter: \(await counter.bump()) \(await counter.bump()) \(unsafe live)")
    }
    await waitForStorage()
    print("after counter: \(unsafe live)")
    // CHECK-NEXT: counter: 1 2 1
    // CHECK-NEXT: after counter: 0

    do {
      let counter = UncheckedCounter()
      print("unchecked counter: \(await counter.bump()) \(await counter.bump()) \(unsafe live)")
    }
    await waitForStorage()
    print("after unchecked counter: \(unsafe live)")
    // CHECK-NEXT: unchecked counter: 1 2 1
    // CHECK-NEXT: after unchecked counter: 0
  }
}
