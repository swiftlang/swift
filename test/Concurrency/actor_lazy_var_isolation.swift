// RUN: %target-swift-frontend -target %target-swift-5.1-abi-triple -swift-version 6 -emit-sil -o /dev/null -verify %s

// REQUIRES: concurrency

@globalActor
actor CustomActor {
  static let shared = CustomActor()
}

final class NonSendable {
  var value = 0
}

@MainActor
protocol P: AnyObject {}

@MainActor
func makeP() -> any P { fatalError() }

@MainActor
func makeMainNS() -> NonSendable { NonSendable() }

@MainActor
func useMainNS(_ x: NonSendable) -> NonSendable { x }

@CustomActor
func makeCustomNS() -> NonSendable { NonSendable() }

func makeNonisolatedNS() -> NonSendable { NonSendable() }

actor ActorWithIsolatedLazyVars {
  // Global-actor-isolated lazy vars of non-Sendable types: backing storage
  // must inherit the global actor isolation instead of isolating to `self`.
  @MainActor private lazy var p: any P = makeP() // expected-note {{property declared here}}
  @MainActor lazy var mainNS: NonSendable = makeMainNS()
  @MainActor private lazy var mainClosure: [NonSendable] = [makeMainNS()].map { useMainNS($0) }
  @CustomActor private lazy var customNS: NonSendable = makeCustomNS() // expected-note {{property declared here}}
  @preconcurrency @MainActor private lazy var preMainNS: NonSendable = makeMainNS()

  // nonisolated(unsafe) lazy var on an actor: backing storage preserves
  // `nonisolated(unsafe)` instead of isolating to `self`.
  nonisolated(unsafe) private lazy var unsafeNS: NonSendable = makeNonisolatedNS() // expected-warning {{'nonisolated(unsafe)' has no effect on property 'unsafeNS', consider using 'nonisolated'}}

  // Plain actor-isolated lazy var still isolates backing storage to `self`.
  private lazy var actorNS: NonSendable = makeNonisolatedNS() // expected-note {{property declared here}}

  @MainActor
  func useMainActorLazyVars() {
    _ = p
    _ = mainNS
    mainNS = makeMainNS()
    _ = mainClosure
    _ = preMainNS
    _ = actorNS // expected-error {{actor-isolated property 'actorNS' can not be referenced from the main actor}}
  }

  @CustomActor
  func useCustomActorLazyVars() {
    _ = customNS
    customNS = makeCustomNS()
  }

  func useFromActor() {
    _ = actorNS
    actorNS = makeNonisolatedNS()
    _ = unsafeNS
    _ = p // expected-error {{main actor-isolated property 'p' can not be referenced on a different actor instance}}
    _ = customNS // expected-error {{global actor 'CustomActor'-isolated property 'customNS' can not be referenced on a different actor instance}}
  }

  nonisolated func useFromNonisolated() {
    _ = unsafeNS
  }
}
