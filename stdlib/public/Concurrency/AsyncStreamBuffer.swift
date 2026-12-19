//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2020-2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import Swift

#if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
#if ASYNC_STREAM_STANDALONE
@_exported import _Concurrency
import Darwin

func _lockWordCount() -> Int {
  let sz =
    MemoryLayout<os_unfair_lock>.size / MemoryLayout<UnsafeRawPointer>.size
  return max(sz, 1)
}

func _lockInit(_ ptr: UnsafeRawPointer) {
  UnsafeMutableRawPointer(mutating: ptr)
    .assumingMemoryBound(to: os_unfair_lock.self)
    .initialize(to: os_unfair_lock())
}

func _lock(_ ptr: UnsafeRawPointer) {
  os_unfair_lock_lock(UnsafeMutableRawPointer(mutating: ptr)
    .assumingMemoryBound(to: os_unfair_lock.self))
}

func _unlock(_ ptr: UnsafeRawPointer) {
  os_unfair_lock_unlock(UnsafeMutableRawPointer(mutating: ptr)
    .assumingMemoryBound(to: os_unfair_lock.self))
}
#else
@_silgen_name("_swift_async_stream_lock_size")
func _lockWordCount() -> Int

@_silgen_name("_swift_async_stream_lock_init")
func _lockInit(_ ptr: UnsafeRawPointer)

@_silgen_name("_swift_async_stream_lock_lock")
func _lock(_ ptr: UnsafeRawPointer)

@_silgen_name("_swift_async_stream_lock_unlock")
func _unlock(_ ptr: UnsafeRawPointer)
#endif

fileprivate func _lockCreate() -> UnsafeRawPointer {
  let ptr = unsafe UnsafeMutableRawPointer.allocate(
    byteCount: _lockWordCount() * MemoryLayout<UnsafeRawPointer>.stride,
    alignment: MemoryLayout<UnsafeRawPointer>.alignment
  )

  unsafe _lockInit(ptr)

  return UnsafeRawPointer(ptr)
}

/// The state machine backing the continuation-based variant of `Async{Throwing}Stream`.
///
/// States:
///
///   - `idle`: The stream buffers new elements depending on its `BufferingPolicy`.
///   **The buffer can be empty.**
///   - `waiting`: The stream enqueues new consumers.
///   **The queue is never empty.**
///   - `draining`:  New consumers drain the buffer. **The stream rejects new elements.**
///   **The buffer starts with at least one element.**
///   - `terminating`: New consumers are enqueued. **The stream rejects new elements.**
///   **The queue can be empty.**
///   - `terminated`: **The stream rejects new elements.**
///   **New consumers are resumed immediately.**
///
/// Transitions:
///
/// ```text
/// Current State   Possible Next State
/// -------------   -------------------
/// idle          ->  idle, waiting, draining, terminating, terminated
/// waiting       ->  idle, waiting, terminating
/// draining      ->  draining, terminating, terminated
/// terminating   ->  terminating, terminated
/// terminated    ->  terminated
/// ```
///
/// Actions:
///
/// - `YieldAction`:
///   - `resume`:  The oldest queued consumer is resumed with the newly yielded value.
///   - `none`:  No action is taken.
///
/// - `NextAction`:
///   - `resume`: The new consumer is resumed with the oldest buffered element or `nil`.
///   - `throw`: The new consumer is resumed by throwing an error of type `Failure`.
///   - `none`:  No action is taken.
///
/// - `TerminateAction`:
///   - `finalize`: The `TerminationHandler` and `finalize()` are invoked.
///   - `none`: No action is taken.
///
/// - `FinalizeAction`:
///   - `resume`: All queued consumers are resumed.
///   - `none`: No action is taken.
///
/// Concurrent Behavior:
///
/// The state machine delivers each yielded element to only a **single consumer;**
/// during concurrent iteration, it enqueues new consumers in a **FIFO queue** and
/// **eventually resumes** them.
///
/// Finishing Behavior:
///
/// A stream **terminated due to cancellation is unfinished**,
/// and can be **finished once during finalization** by calling one of the `finish` methods.
/// If no such call occurs during finalization (e.g., in `onTermination`),
/// the stream is **finished automatically** after `onTermination` returns.
@safe
internal final class _AsyncStreamStorage<
  Element, Failure: Error, OnTermination
>: @unchecked Sendable {
  struct Continuation {
    enum BufferingPolicy {
      case unbounded

      case bufferingOldest(Int)

      case bufferingNewest(Int)
    }

    enum YieldResult {
      case enqueued(remaining: Int)

      case dropped(Element)

      case terminated
    }

    enum Termination {
      case finished(Failure?)

      case cancelled
    }
  }

  @safe
  struct StateMachine: ~Copyable {
    typealias Buffer = _Deque<Element>
    typealias Consumer = UnsafeContinuation<Result<Element?, Failure>, Never> // TODO: Switch to ~Copyable Continuation
    typealias Consumers = _Deque<Consumer> // TODO: Switch to UniqueDeque
    typealias TerminationReason = Continuation.Termination
    typealias TerminationHandler = OnTerminationBox<Element, Failure, OnTermination>

    @unsafe
    enum State: ~Copyable {
      struct Idle: ~Copyable {
        var buffer: Buffer
        let bufferingPolicy: Continuation.BufferingPolicy
        var terminationHandler: TerminationHandler?
      }

      @unsafe
      struct Waiting: ~Copyable {
        var consumers: Consumers
        let bufferingPolicy: Continuation.BufferingPolicy
        var terminationHandler: TerminationHandler?
      }

      struct Draining: ~Copyable {
        var buffer: Buffer
        var terminationReason: TerminationReason
        var terminationHandler: TerminationHandler? // TODO: Remove this in a follow-up PR
      }

      @unsafe
      struct Terminating: ~Copyable {
        var consumers: Consumers
        var terminationReason: TerminationReason
        var terminationHandler: TerminationHandler? // TODO: Remove this in a follow-up PR
      }

      struct Terminated: ~Copyable {
        var failure: Failure?
        var terminationHandler: TerminationHandler? // TODO: Remove this in a follow-up PR
      }

      case idle(Idle)

      case waiting(Waiting)

      case draining(Draining)

      case terminating(Terminating)

      case terminated(Terminated)
    }

    @unsafe
    enum YieldAction: ~Copyable {
      case resume(
        consumer: Consumer,
        element: Element, // Future note: Swift 6 enabled? Replace with Disconnected<Element>
        yieldResult: Continuation.YieldResult // Future note: Swift 6 enabled? Replace with Disconnected<Continuation.YieldResult>
      )

      case none(yieldResult: Continuation.YieldResult)
    }

    @unsafe
    enum NextAction: ~Copyable {
      case resume(
        consumer: Consumer,
        element: Element?
      )

      case `throw`(
        consumer: Consumer,
        failure: Failure
      )

      case none
    }

    enum TerminateAction: ~Copyable {
      case finalize(terminationHandler: TerminationHandler?)

      case none
    }

    @unsafe
    enum FinalizeAction: ~Copyable {
      case resume(
        consumers: Consumers,
        failure: Failure?
      )

      case none
    }

    private var state: State

    init(state: consuming State) {
      unsafe self.state = unsafe state
    }

    init(bufferingPolicy: Continuation.BufferingPolicy) {
      unsafe self.state = unsafe .idle(.init(
        buffer: [],
        bufferingPolicy: bufferingPolicy
      ))
    }
  }

  private let lock: UnsafeRawPointer
  private var stateMachine: StateMachine

  init(bufferingPolicy: Continuation.BufferingPolicy) {
    unsafe self.lock = _lockCreate()
    self.stateMachine = StateMachine(
      bufferingPolicy: bufferingPolicy
    )
  }

  deinit {
    self.terminate(.cancelled)
    unsafe self.lock.deallocate()
  }
}

extension _AsyncStreamStorage.StateMachine {
  enum BufferingNewestDecision {
    case append

    case dropOldestValue

    case dropNewValue

    init(bufferCount: Int, limit: Int) {
      if bufferCount < limit && limit > .zero {
        self = .append

      } else if bufferCount >= limit && limit > .zero {
        self = .dropOldestValue

      } else {
        self = .dropNewValue
      }
    }
  }

  func getOnTermination() -> TerminationHandler? {
    switch unsafe self.state { // TODO: Return a TerminationHandler only in certain states
    case .idle(let idle):
      return idle.terminationHandler

    case .waiting(let waiting):
      return unsafe waiting.terminationHandler

    case .draining(let draining):
      return draining.terminationHandler

    case .terminating(let terminating):
      return unsafe terminating.terminationHandler

    case .terminated(let terminated):
      return terminated.terminationHandler
    }
  }

  mutating func setOnTermination(_ newValue: consuming TerminationHandler?) -> TerminationHandler? {
    let previous: TerminationHandler?

    switch unsafe consume self.state { // TODO: Set a TerminationHandler only in certain states
    case .idle(var idle):
      previous = idle.terminationHandler
      idle.terminationHandler = newValue
      unsafe self = .init(state: .idle(idle))

    case .waiting(var waiting):
      previous = unsafe waiting.terminationHandler
      unsafe waiting.terminationHandler = newValue
      unsafe self = .init(state: .waiting(waiting))

    case .draining(var draining):
      previous = draining.terminationHandler
      draining.terminationHandler = newValue
      unsafe self = .init(state: .draining(draining))

    case .terminating(var terminating):
      previous = unsafe terminating.terminationHandler
      unsafe terminating.terminationHandler = newValue
      unsafe self = .init(state: .terminating(terminating))

    case .terminated(var terminated):
      previous = terminated.terminationHandler
      terminated.terminationHandler = newValue
      unsafe self = .init(state: .terminated(terminated))
    }

    return previous
  }

  mutating func yield(_ value: consuming sending Element) -> YieldAction {
    switch unsafe consume self.state {
    case .idle(var idle):
      switch idle.bufferingPolicy {
      case .unbounded:
        idle.buffer.append(value)
        unsafe self = .init(state: .idle(idle))
        return unsafe .none(yieldResult: .enqueued(remaining: .max))

      case .bufferingOldest(let limit):
        if idle.buffer.count < limit {
          idle.buffer.append(value)
          let count = idle.buffer.count
          unsafe self = .init(state: .idle(idle))
          return unsafe .none(yieldResult: .enqueued(remaining: limit - count))

        } else {
          unsafe self = .init(state: .idle(idle))
          return unsafe .none(yieldResult: .dropped(value))
        }

      case .bufferingNewest(let limit):
        let decision = BufferingNewestDecision(
          bufferCount: idle.buffer.count,
          limit: limit
        )

        switch decision {
        case .append:
          idle.buffer.append(value)
          let count = idle.buffer.count
          unsafe self = .init(state: .idle(idle))
          return unsafe .none(yieldResult: .enqueued(remaining: limit - count))

        case .dropOldestValue:
          let droppedValue = idle.buffer.removeFirst()
          idle.buffer.append(value)
          unsafe self = .init(state: .idle(idle))
          return unsafe .none(yieldResult: .dropped(droppedValue))

        case .dropNewValue:
          unsafe self = .init(state: .idle(idle))
          return unsafe .none(yieldResult: .dropped(value))
        }
      }

    case .waiting(var waiting):
      let bufferingPolicy = unsafe waiting.bufferingPolicy
      let consumer = unsafe waiting.consumers.removeFirst()

      if unsafe waiting.consumers.isEmpty {
        unsafe self = .init(state: .idle(.init(
          buffer: [],
          bufferingPolicy: waiting.bufferingPolicy,
          terminationHandler: waiting.terminationHandler.take()
        )))

      } else {
        unsafe self = .init(state: .waiting(waiting))
      }

      switch bufferingPolicy {
      case .unbounded:
        return unsafe .resume(
          consumer: consumer,
          element: value,
          yieldResult: .enqueued(remaining: .max)
        )

      case .bufferingOldest(let limit), .bufferingNewest(let limit):
        return unsafe .resume(
          consumer: consumer,
          element: value,
          yieldResult: .enqueued(remaining: limit)
        )
      }

    case .draining(let draining):
      unsafe self = .init(state: .draining(draining))
      return unsafe .none(yieldResult: .terminated)

    case .terminating(let terminating):
      unsafe self = .init(state: .terminating(terminating))
      return unsafe .none(yieldResult: .terminated)

    case .terminated(let terminated):
      unsafe self = .init(state: .terminated(terminated))
      return unsafe .none(yieldResult: .terminated)
    }
  }

  mutating func next(_ consumer: consuming Consumer) -> NextAction {
    switch unsafe consume self.state {
    case .idle(var idle):
      if idle.buffer.isEmpty {
        unsafe self = .init(state: .waiting(.init(
          consumers: [consumer],
          bufferingPolicy: idle.bufferingPolicy,
          terminationHandler: idle.terminationHandler.take()
        )))
        return unsafe .none

      } else {
        let element = idle.buffer.removeFirst()
        unsafe self = .init(state: .idle(idle))
        return unsafe .resume(
          consumer: consumer,
          element: element
        )
      }

    case .waiting(var waiting):
      unsafe waiting.consumers.append(consumer)
      unsafe self = .init(state: .waiting(waiting))
      return unsafe .none

    case .draining(var draining):
      let element = draining.buffer.removeFirst()

      switch draining.terminationReason {
      case .finished(let failure) where draining.buffer.isEmpty:
        unsafe self = .init(state: .terminated(.init(
          failure: failure,
          terminationHandler: draining.terminationHandler.take()
        )))

      case .cancelled where draining.buffer.isEmpty:
        unsafe self = .init(state: .terminating(.init(
          consumers: [],
          terminationReason: draining.terminationReason,
          terminationHandler: draining.terminationHandler.take()
        )))

      default:
        unsafe self = .init(state: .draining(draining))
      }

      return unsafe .resume(
        consumer: consumer,
        element: element
      )

    case .terminating(var terminating):
      unsafe terminating.consumers.append(consumer)
      unsafe self = .init(state: .terminating(terminating))
      return unsafe .none

    case .terminated(let terminated):
      unsafe self = .init(state: .terminated(.init()))

      switch terminated.failure {
      case .some(let failure):
        return unsafe .throw(
          consumer: consumer,
          failure: failure
        )

      case .none:
        return unsafe .resume(
          consumer: consumer,
          element: nil
        )
      }
    }
  }

  mutating func terminate(_ terminationReason: TerminationReason) -> TerminateAction {
    switch unsafe consume self.state {
    case .idle(var idle):
      switch terminationReason {
      case .finished(let failure) where idle.buffer.isEmpty:
        unsafe self = .init(state: .terminated(.init(
          failure: failure
        )))

      case .cancelled where idle.buffer.isEmpty:
        unsafe self = .init(state: .terminating(.init(
          consumers: [],
          terminationReason: terminationReason
        )))

      default:
        unsafe self = .init(state: .draining(.init(
          buffer: idle.buffer,
          terminationReason: terminationReason
        )))
      }

      return .finalize(
        terminationHandler: idle.terminationHandler.take()
      )

    case .waiting(var waiting):
      unsafe self = .init(state: .terminating(.init(
        consumers: waiting.consumers,
        terminationReason: terminationReason
      )))
      return unsafe .finalize(
        terminationHandler: waiting.terminationHandler.take()
      )

    case .draining(var draining):
      if case .cancelled = draining.terminationReason {
        draining.terminationReason = terminationReason
      }
      unsafe self = .init(state: .draining(draining))
      return .none

    case .terminating(var terminating):
      if case .cancelled = unsafe terminating.terminationReason {
        unsafe terminating.terminationReason = terminationReason
      }
      unsafe self = .init(state: .terminating(terminating))
      return .none

    case .terminated(let terminated):
      unsafe self = .init(state: .terminated(terminated))
      return .none
    }
  }

  mutating func finalize() -> FinalizeAction {
    switch unsafe consume self.state {
    case .idle(let idle):
      unsafe self = .init(state: .idle(idle))
      return unsafe .none

    case .waiting(let waiting):
      unsafe self = .init(state: .waiting(waiting))
      return unsafe .none

    case .draining(var draining):
      if case .cancelled = draining.terminationReason {
        draining.terminationReason = .finished(nil)
      }
      unsafe self = .init(state: .draining(draining))
      return unsafe .none

    case .terminating(var terminating):
      let failure: Failure?

      switch unsafe terminating.terminationReason {
      case .finished(let withFailure):
        failure = withFailure

      case .cancelled:
        failure = nil
      }

      if unsafe terminating.consumers.isEmpty {
        unsafe self = .init(state: .terminated(.init(
          failure: failure,
          terminationHandler: terminating.terminationHandler.take()
        )))
        return unsafe .none

      } else {
        unsafe self = .init(state: .terminated(.init(
          terminationHandler: terminating.terminationHandler.take()
        )))
        return unsafe .resume(
          consumers: terminating.consumers,
          failure: failure
        )
      }

    case .terminated(let terminated):
      unsafe self = .init(state: .terminated(terminated))
      return unsafe .none
    }
  }
}

extension _AsyncStreamStorage {
  func getOnTermination() -> StateMachine.TerminationHandler? {
    return withLock { state in
      return state.getOnTermination()
    }
  }

  func setOnTermination(_ newValue: StateMachine.TerminationHandler?) {
    // The handler we're replacing must be released after the lock is
    // dropped: an adopter may have composed a chain of handlers, and releasing
    // that chain can run arbitrary `deinit` code
    let previous = withLock { state in
      return state.setOnTermination(newValue)
    }
    withExtendedLifetime(previous) {}
  }

  func yield(_ value: consuming sending Element) -> Continuation.YieldResult {
    unsafe _lock(self.lock)
    let action = unsafe self.stateMachine.yield(value)
    unsafe _unlock(self.lock)

    switch unsafe consume action {
    case .resume(let consumer, let element, let yieldResult):
      unsafe consumer.resume(returning: .success(element))
      return yieldResult

    case .none(let yieldResult):
      return yieldResult
    }
  }

  func next(_ consumer: consuming StateMachine.Consumer) {
    let action = withLock { state in
      return unsafe state.next(consumer)
    }

    switch unsafe consume action {
    case .resume(let consumer, let element):
      unsafe consumer.resume(returning: .success(element))

    case .throw(let consumer, let failure):
      unsafe consumer.resume(returning: .failure(failure))

    case .none:
      return
    }
  }

  nonisolated(nonsending) func next() async throws(Failure) -> Element? {
    return try await withTaskCancellationHandler {
      return unsafe await withUnsafeContinuation { consumer in
        unsafe self.next(consumer)
      }
    } onCancel: {
      self.terminate(.cancelled)
    }.get()
  }

  func terminate(_ terminationReason: Continuation.Termination) {
    let terminateAction = withLock { state in
      return state.terminate(terminationReason)
    }

    guard
      case .finalize(let terminationHandler) = consume terminateAction
    else { return }

    terminationHandler?(terminationReason)

    let finalizeAction = withLock { state in
      return unsafe state.finalize()
    }

    switch unsafe consume finalizeAction {
    case .resume(var consumers, let failure):
      if let failure {
        let consumer = unsafe consumers.removeFirst()
        unsafe consumer.resume(returning: .failure(failure))
      }

      while let consumer = unsafe consumers.popFirst() {
        unsafe consumer.resume(returning: .success(nil))
      }

    case .none:
      return
    }
  }
}

extension _AsyncStreamStorage {
  @safe
  private func withLock<Value: ~Copyable>(
    _ body: (inout StateMachine) -> Value
  ) -> Value {
    unsafe _lock(self.lock)

    defer { unsafe _unlock(self.lock) }

    return body(&self.stateMachine)
  }
}

// this is used to store closures; which are two words
final class _AsyncStreamCriticalStorage<Contents>: @unchecked Sendable {
  var _value: Contents
  private init(_doNotCallMe: ()) {
    fatalError("_AsyncStreamCriticalStorage must be initialized by create")
  }

  private func lock() {
    let ptr =
      unsafe UnsafeRawPointer(Builtin.projectTailElems(self, UnsafeRawPointer.self))
    unsafe _lock(ptr)
  }

  private func unlock() {
    let ptr =
      unsafe UnsafeRawPointer(Builtin.projectTailElems(self, UnsafeRawPointer.self))
    unsafe _unlock(ptr)
  }

  var value: Contents {
    get {
      lock()
      let contents = _value
      unlock()
      return contents
    }

    set {
      lock()
      withExtendedLifetime(_value) {
        _value = newValue
        unlock()
      }
    }
  }

  /// Atomically replaces the contents with `nil` and returns the previous
  /// contents. At most one caller observes a non-`nil` value.
  func take<Wrapped>() -> Contents where Contents == Wrapped? {
    lock()
    let contents = _value
    _value = nil
    unlock()
    return contents
  }

  static func create(_ initial: Contents) -> _AsyncStreamCriticalStorage {
    let minimumCapacity = _lockWordCount()
    let storage = unsafe Builtin.allocWithTailElems_1(
      _AsyncStreamCriticalStorage.self,
      minimumCapacity._builtinWordValue,
      UnsafeRawPointer.self
    )

    let state =
      unsafe UnsafeMutablePointer<Contents>(Builtin.addressof(&storage._value))
    unsafe state.initialize(to: initial)
    let ptr = unsafe UnsafeRawPointer(
      Builtin.projectTailElems(storage, UnsafeRawPointer.self))
    unsafe _lockInit(ptr)
    return storage
  }
}
#endif
