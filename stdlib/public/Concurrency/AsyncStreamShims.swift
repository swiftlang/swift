//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import Swift

#if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

internal final class OnTerminationBox<
  Element, Failure: Error, Termination
> {
  typealias Storage = _AsyncStreamStorage<Element, Failure, Termination>
  typealias OnTermination = @Sendable (Termination) -> Void
  typealias Map = (Storage.Continuation.Termination) -> Termination

  let onTermination: OnTermination
  let map: Map

  init(
    onTermination: @escaping OnTermination,
    map: @escaping Map
  ) {
    self.onTermination = onTermination
    self.map = map
  }

  func callAsFunction(_ terminationReason: Storage.Continuation.Termination) {
    onTermination(map(terminationReason))
  }
}

// MARK: - AsyncStream Shims

// BufferingPolicy

extension AsyncStream.Continuation.BufferingPolicy {
  func asStorageBufferingPolicy()
  -> AsyncStream<Element>.Storage.Continuation.BufferingPolicy {
    switch self {
    case .unbounded:
      return .unbounded

    case let .bufferingOldest(limit):
      return .bufferingOldest(limit)

    case let .bufferingNewest(limit):
      return .bufferingNewest(limit)
    }
  }
}

// TerminationHandler & Termination

extension AsyncStream.Continuation {
  internal typealias Storage = AsyncStream<Element>.Storage

  func asStreamTermination(
    _ terminationReason: Storage.Continuation.Termination
  ) -> Termination {
    switch terminationReason {
    case .finished:
      return .finished

    case .cancelled:
      return .cancelled
    }
  }

  func box(
    _ onTermination: (@Sendable (Termination) -> Void)?
  ) -> OnTerminationBox<Element, Never, Termination>? {
    guard let onTermination else { return nil }

    return .init(onTermination: onTermination, map: asStreamTermination)
  }

  func unbox(
    _ onTerminationBox: OnTerminationBox<Element, Never, Termination>?
  ) -> (@Sendable (Termination) -> Void)? {
    return onTerminationBox?.onTermination
  }
}

// YieldResult

extension _AsyncStreamStorage.Continuation.YieldResult {
  func asStreamYieldResult()
  -> AsyncStream<Element>.Continuation.YieldResult {
    switch self {
    case let .enqueued(remaining):
      return .enqueued(remaining: remaining)

    case let .dropped(element):
      return .dropped(element)

    case .terminated:
      return .terminated
    }
  }
}

// MARK: - AsyncThrowingStream Shims

// BufferingPolicy

extension AsyncThrowingStream.Continuation.BufferingPolicy {
  func asStorageBufferingPolicy()
  -> AsyncThrowingStream<Element, Failure>.Storage.Continuation.BufferingPolicy {
    switch self {
    case .unbounded:
      return .unbounded

    case let .bufferingOldest(limit):
      return .bufferingOldest(limit)

    case let .bufferingNewest(limit):
      return .bufferingNewest(limit)
    }
  }
}

// TerminationHandler & Termination

extension AsyncThrowingStream.Continuation {
  internal typealias Storage = AsyncThrowingStream<Element, Failure>.Storage

  func asStreamTermination(
    _ terminationReason: Storage.Continuation.Termination
  ) -> Termination {
    switch terminationReason {
    case let .finished(failure):
      return .finished(failure)

    case .cancelled:
      return .cancelled
    }
  }

  func box(
    _ onTermination: (@Sendable (Termination) -> Void)?
  ) -> OnTerminationBox<Element, Failure, Termination>? {
    guard let onTermination else { return nil }

    return .init(onTermination: onTermination, map: asStreamTermination)
  }

  func unbox(
    _ onTerminationBox: OnTerminationBox<Element, Failure, Termination>?
  ) -> (@Sendable (Termination) -> Void)? {
    return onTerminationBox?.onTermination
  }
}

// YieldResult

extension _AsyncStreamStorage.Continuation.YieldResult {
  func asStreamYieldResult()
  -> AsyncThrowingStream<Element, Failure>.Continuation.YieldResult {
    switch self {
    case let .enqueued(remaining):
      return .enqueued(remaining: remaining)

    case let .dropped(element):
      return .dropped(element)

    case .terminated:
      return .terminated
    }
  }
}
#endif
