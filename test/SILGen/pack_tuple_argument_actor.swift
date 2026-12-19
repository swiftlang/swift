// RUN: %target-swift-frontend -emit-sil -sil-verify-all -target %target-swift-5.9-abi-triple -primary-file %s -o /dev/null
// REQUIRES: concurrency

// #83194
actor Channel {
  func send<each T: Sendable>(_ values: (repeat each T)) async throws {}

  func relay<each T: Sendable>(_ values: (repeat each T)) async throws {
    try await send(values)
  }
}
