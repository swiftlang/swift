// RUN: %target-swift-frontend -target %target-swift-5.7-abi-triple -swift-version 6 -O -parse-as-library -emit-sil %s -sil-verify-all -o /dev/null

// REQUIRES: concurrency

// https://github.com/swiftlang/swift/issues/94770
// SILCombine's existential-box cast peephole must not leak the boxed value
// on paths which don't reach the cast (here: the early return in the catch).

enum Failure: Error { case disconnected(String) }

struct Cursor<C> {
  let clock: C
  mutating func next(isolation: isolated (any Actor)?) async throws(Failure) {
    throw .disconnected("closed")
  }
}

public func start(clock: ContinuousClock) {
  Task {
    do {
      var cursor = Cursor(clock: clock)
      try await cursor.next(isolation: MainActor.shared)
    } catch {
      if Task.isCancelled { return }
      print(error as? Failure as Any)
    }
  }
}
// RUN: not --crash %target-swift-frontend -enable-sil-opaque-values -target %target-swift-5.7-abi-triple -swift-version 6 -O -parse-as-library -emit-sil %s -sil-verify-all -o /dev/null
