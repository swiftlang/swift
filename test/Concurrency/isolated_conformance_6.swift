// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.1-abi-triple -swift-version 6 %s

// REQUIRES: concurrency

protocol P: SendableMetatype {
  func f()
}

@preconcurrency
protocol Q: SendableMetatype {
  func f()
}

// expected-error@+1{{cannot form main actor-isolated conformance of 'PSendableSMainActor' to SendableMetatype-inheriting protocol 'P'}}
@MainActor struct PSendableSMainActor: @MainActor P {
  func f() { }
}

// expected-warning@+1{{cannot form main actor-isolated conformance of 'QSendableSMainActor' to SendableMetatype-inheriting protocol 'Q'}}
@MainActor struct QSendableSMainActor: @MainActor Q {
  func f() { }
}

protocol Proto {
  func doThing()
}

actor OtherActor { }

@globalActor
struct SomeGlobalActor {
  static let shared = OtherActor()
}

struct MainType: @MainActor Proto {
  func doThing() { }
}

struct OtherType: @SomeGlobalActor Proto {
  func doThing() { }
}

func acceptTwo<T: Proto, U: Proto>(_ v1: T, _ v2: U) { }

@MainActor func testMultipleIsolatedGenericArgs() {
  acceptTwo(MainType(), MainType()) // okay
  acceptTwo(MainType(), OtherType()) // expected-error{{global actor 'SomeGlobalActor'-isolated conformance of 'OtherType' to 'Proto' cannot be used in main actor-isolated context}}
  acceptTwo(OtherType(), MainType()) // expected-error{{global actor 'SomeGlobalActor'-isolated conformance of 'OtherType' to 'Proto' cannot be used in main actor-isolated context}}
}

// Every mismatched conformance is diagnosed, not just the first one.
func testMultipleIsolatedGenericArgsFromOutside(m: MainType, o: OtherType) {
  acceptTwo(m, o)
  // expected-error@-1{{main actor-isolated conformance of 'MainType' to 'Proto' cannot be used in nonisolated context}}
  // expected-error@-2{{global actor 'SomeGlobalActor'-isolated conformance of 'OtherType' to 'Proto' cannot be used in nonisolated context}}
}

// An isolated conformance that is only reachable through an associated type
// of a nonisolated conformance used to be missed.
// https://github.com/swiftlang/swift/issues/87993
protocol Foo {
  associatedtype Associated
}

protocol MaybeIsolated {
  func method()
}

extension Foo where Associated: MaybeIsolated {
  func callMaybeIsolatedMethod(on associated: Associated) {
    associated.method()
  }
}

struct MyFoo: Foo {
  struct Associated: @MainActor MaybeIsolated {
    @MainActor func method() { }
  }

  nonisolated func nonisolatedCallMethod(on associated: Associated) {
    self.callMaybeIsolatedMethod(on: associated)
    // expected-error@-1{{main actor-isolated conformance of 'MyFoo.Associated' to 'MaybeIsolated' cannot be used in nonisolated context}}
  }

  @MainActor func mainActorCallMethod(on associated: Associated) {
    self.callMaybeIsolatedMethod(on: associated) // okay
  }
}

// ... and so is an isolated conformance to one protocol of a composition when
// the other protocol comes first.
protocol CompositionP { }

protocol CompositionQ {
  func fn()
}

struct CompositionS: CompositionP, @SomeGlobalActor CompositionQ {
  func fn() { }
}

func callViaComposition<Z: CompositionP & CompositionQ>(_ z: Z) { }

func testCompositionFromOutside(s: CompositionS) {
  callViaComposition(s) // expected-error{{global actor 'SomeGlobalActor'-isolated conformance of 'CompositionS' to 'CompositionQ' cannot be used in nonisolated context}}
}

@MainActor func testCompositionFromMainActor(s: CompositionS) {
  callViaComposition(s) // expected-error{{global actor 'SomeGlobalActor'-isolated conformance of 'CompositionS' to 'CompositionQ' cannot be used in main actor-isolated context}}
}

@SomeGlobalActor func testCompositionFromSameActor(s: CompositionS) {
  callViaComposition(s) // okay
}
