// RUN: %target-swift-frontend %s \
// RUN:   -target %target-swift-5.1-abi-triple \
// RUN:   -emit-sil \
// RUN:   -enable-experimental-feature OnceFunctions \
// RUN:   -swift-version 6 \
// RUN:   -verify

// With opaque values, a closure can be address-lowered before its caller.
// RUN: %target-swift-frontend %s \
// RUN:   -target %target-swift-5.1-abi-triple \
// RUN:   -emit-sil \
// RUN:   -enable-experimental-feature OnceFunctions \
// RUN:   -enable-sil-opaque-values \
// RUN:   -swift-version 6 \
// RUN:   -verify

// REQUIRES: swift_feature_OnceFunctions
// REQUIRES: concurrency

class NS {}

struct NCS: ~Copyable, ~Sendable {
  func test() {}
}

func useValue(_ ns: NS) {}

func sendValue(_ ns: sending NS) {}

func useGeneric<T>(_ t: T) {}

func calledExactlyOnce(_ f: @once () -> Void) { f() }

func testNeverSentUsableAfter() {
  let ns1 = NS()

  calledExactlyOnce { [ns1] in
    useValue(ns1)
  }

  useValue(ns1) // Ok

  let ns2 = NS()
  calledExactlyOnce {
    useValue(ns2)
  }

  useValue(ns2) // Ok
}

func testPassingToTask() {
  let ns = NS()

  calledExactlyOnce { // expected-error {{sending 'ns' risks causing data races}} expected-note {{'ns' used after being passed as a 'sending' parameter; Later uses could race}}
    Task { _ = ns }
  }

  useValue(ns) // expected-note {{access can happen concurrently}}
}

@MainActor func take(_ ns: NS) {}

func calledExactlyOnceAsync(_ f: @once () async -> Void) async { await f() }

func testSentInsideBodyRemainsSent() async {
  let ns = NS()
  await calledExactlyOnceAsync { // expected-error {{sending 'ns' risks causing data races}} expected-note {{'ns' used after being passed as a 'sending' parameter; Later uses could race}}
    await take(ns) // crosses an isolation boundary
  }
  useValue(ns) // expected-note {{access can happen concurrently}}
}

// Explicitly `sending` captures are always sent and never undone.
func testSendingCaptureAlwaysPermanent(_ ns: sending NS) {
  calledExactlyOnce { [sending ns] in // expected-error {{sending 'ns' risks causing data races}} expected-note {{'ns' used after being passed as a 'sending' parameter; Later uses could race}}
    useValue(ns)
  }
  useValue(ns) // expected-note {{access can happen concurrently}}
}

func testIndependentCapturesDoNotEntangle() async {
  let ns1 = NS()
  let ns2 = NS()

  await calledExactlyOnceAsync { // expected-error {{sending 'ns1' risks causing data races}} expected-note {{'ns1' used after being passed as a 'sending' parameter; Later uses could race}}
    await take(ns1)
    useValue(ns2)
  }

  useValue(ns1) // expected-note {{access can happen concurrently}}
  useValue(ns2) // Ok

  func merge<T>(_: T, _: T) {}
  func send(_: sending NS) {}

  let ns3 = NS()
  let ns4 = NS()

  calledExactlyOnce {
    merge(ns3, ns4)
  }

  // FIXME: The following code shouldn't be valid. `ns3` and `ns4` are merged together in the closure and shouldn't be allowed to be sent separately later.
  send(ns3)
  send(ns4)
}

actor A {
  func run(_ f: @once () -> Void) { f() }
}

func testIsolationCrossingCallAlwaysSends(_ a: A) async {
  let ns = NS()
  await a.run { // expected-error {{sending 'ns' risks causing data races}} expected-note {{'ns' used after being passed as a 'sending' parameter; Later uses could race}}
    useValue(ns) // never sent
  }

  // but `a.run(...)` crosses isolation which also sends `ns`
  useValue(ns) // expected-note {{access can happen concurrently}}
}

// A capture that's listed without `sending` isn't inferred to be `sending`,
// just like in a regular closure.
func testExplicitCaptureIsNotSent() {
  let ns = NS()
  calledExactlyOnce { [ns] in
    sendValue(ns) // expected-error {{sending 'ns' risks causing data races}}
    // expected-note@-1 {{'ns' is passed as a 'sending' parameter; Uses in callee may race with code in the current isolation context}}
  }

  calledExactlyOnce { [x = NS()] in
    sendValue(x) // expected-error {{sending 'x' risks causing data races}}
    // expected-note@-1 {{'x' is passed as a 'sending' parameter; Uses in callee may race with code in the current isolation context}}
  }
}

func testExplicitAndImplicitCaptures() {
  let ns1 = NS()
  let ns2 = NS()
  calledExactlyOnce { [ns1] in // expected-error {{sending 'ns2' risks causing data races}}
    // expected-note@-1 {{'ns2' used after being passed as a 'sending' parameter; Later uses could race}}
    sendValue(ns2)
    useValue(ns1)
  }

  useValue(ns1) // Ok
  useValue(ns2) // expected-note {{access can happen concurrently}}
}

func testExplicitCaptureOfParameter(_ ns: NS) {
  calledExactlyOnce { [ns] in
    useValue(ns)
  }

  useValue(ns) // Ok
}

// An entry in an outer closure's capture list isn't inferred to be `sending`
// by an inner closure that captures it implicitly either.
func testOuterClosureCaptureListEntry() {
  let ns = NS()
  calledExactlyOnce { [ns] in
    calledExactlyOnce {
      useValue(ns)
    }
    useValue(ns)
  }

  calledExactlyOnce { [ns] in
    calledExactlyOnce {
      sendValue(ns) // expected-error {{sending 'ns' risks causing data races}}
      // expected-note@-1 {{'ns' is passed as a 'sending' parameter; Uses in callee may race with code in the current isolation context}}
    }
  }
}

func testExplicitCaptureIsolationCrossingCall(_ a: A) async {
  let ns = NS()
  await a.run { [ns] in // expected-error {{sending value of non-Sendable type}}
    // expected-note@-1 {{to actor-isolated instance method 'run' risks causing data races between actor-isolated and local nonisolated uses}}
    useValue(ns)
  }

  // The send of `ns` with the closure isn't undone after the call.
  useValue(ns) // expected-note {{access can happen concurrently}}
}

func testReabstractedEscapingClosure() {
  func identity<T>(_ f: @escaping (T) -> Void) -> (T) -> Void { f }

  func callExactlyOnce(_ f: @once (NS) -> Void) {
    f(NS())
  }

  let ns = NS()

  let closure: (NS) -> Void = { x in
    useValue(ns)
    useValue(x)
  }

  callExactlyOnce(identity(closure))
  useValue(ns) // Ok (nothing is sent in the closure)
}

func testGenericParameterCapture<T>(_ value: T) {
  calledExactlyOnce {
    useGeneric(value) // expected-error {{sending 'value' risks causing data races}} expected-note {{'value' is captured by a nonisolated closure. nonisolated uses in closure may race against code in the current isolation context}}
  }

  useGeneric(value)
}

func testGenericSendingParameterCapture<T>(_ value: sending T) {
  calledExactlyOnce {
    useGeneric(value)
  }

  useGeneric(value) // Ok
}

func testVarCapturedNotMutated() {
  var value = NS()
  value = NS()
  calledExactlyOnce {
    useValue(value)
  }
  useValue(value) // Ok
}

func testNoncopyableRefAndUndo() {
  let v = NCS()
  calledExactlyOnce {
    v.test()
  }

  _ = v
}

func testNoncopyableRefAndUndoBorrowed(v: borrowing NCS) {
  calledExactlyOnce {
    v.test() // expected-error {{sending 'v' risks causing data races}}
    // expected-note@-1 {{'v' is captured by a nonisolated closure. nonisolated uses in closure may race against code in the current isolation context}}
  }

  _ = v
}

func testVarMutatedInClosure() {
  var value = NS()

  calledExactlyOnce {
    value = NS()
    useValue(value)
  }

  useValue(value) // Ok
}

func returnGeneric<T>(_ f: @once () -> T) -> T { f() }

func testClosureWithIndirectResult() {
  let ns1 = NS()
  let ns2 = NS()
  _ = returnGeneric { // expected-error {{sending 'ns2' risks causing data races}} expected-note {{'ns2' used after being passed as a 'sending' parameter; Later uses could race}}
    useValue(ns1)
    sendValue(ns2)
    return 1
  }
  useValue(ns1) // Ok
  useValue(ns2) // expected-note {{access can happen concurrently}}
}
