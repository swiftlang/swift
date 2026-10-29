// RUN: %target-swift-frontend -emit-sil -o /dev/null -verify -swift-version 6 -target %target-swift-6.2-abi-triple -enable-experimental-feature OnewayCalls -parse-as-library %s

// REQUIRES: concurrency
// REQUIRES: swift_feature_OnewayCalls

// The arguments of a 'nowait' call are sent to the callee while the caller
// continues, like 'sending' arguments: a non-Sendable value may not be used
// after it was sent, and a value which is not disconnected may not be sent

class NonSendable {
  var x = 0
}

actor A {
  func take(_ ns: NonSendable) {}
  func takeAsync(_ ns: NonSendable) async {}
  func takeInt(_ i: Int) {}
}

func nowaitDisconnected(_ a: A) {
  let ns = NonSendable()
  nowait a.take(ns)
}

func useAfterNowait(_ a: A) {
  let ns = NonSendable()
  nowait a.take(ns) // expected-error{{sending 'ns' risks causing data races}}
  // expected-note@-1{{'ns' is captured by a actor-isolated closure. actor-isolated uses in closure may race against later nonisolated uses}}
  print(ns.x) // expected-note{{access can happen concurrently}}
}

func nowaitTwice(_ a: A) {
  let ns = NonSendable()
  nowait a.take(ns) // expected-error{{sending 'ns' risks causing data races}}
  // expected-note@-1{{'ns' is captured by a actor-isolated closure. actor-isolated uses in closure may race against later nonisolated uses}}
  nowait a.take(ns) // expected-note{{access can happen concurrently}}
}

func nowaitTaskIsolatedParameter(_ a: A, _ ns: NonSendable) {
  nowait a.take(ns) // expected-error{{sending 'ns' risks causing data races}}
  // expected-note@-1{{'ns' is captured by a actor-isolated closure. actor-isolated uses in closure may race against code in the current isolation context}}
}

// 'nowait' of an async call
func useAfterGeneralNowait(_ a: A) {
  let ns = NonSendable()
  nowait a.takeAsync(ns) // expected-error{{sending 'ns' risks causing data races}}
  // expected-note@-1{{'ns' used after being passed as a 'sending' parameter; Later uses could race}}
  print(ns.x) // expected-note{{access can happen concurrently}}
}

func sendableArguments(_ a: A) {
  let i = 1
  nowait a.takeInt(i)
  print(i)
}

@MainActor
func nowaitMainActorIsolatedParameter(_ a: A, _ ns: NonSendable) {
  nowait a.take(ns) // expected-error{{sending 'ns' risks causing data races}}
  // expected-note@-1{{main actor-isolated 'ns' is captured by a actor-isolated closure. actor-isolated uses in closure may race against later main actor-isolated uses}}
}

actor B {
  var state = NonSendable()

  func take(_ ns: NonSendable) {}
  func takeAsync(_ ns: NonSendable) async {}

  // The task runs on this actor too, so these are same-actor uses
  func nowaitOwnStateToSelf() {
    nowait self.take(state)
    nowait self.takeAsync(state)
    nowait takeOnActor(state, on: self)
    nowait takeOnActorAsync(state, on: self)
    state.x += 1
  }

  func nowaitOwnState(_ a: A) {
    nowait a.take(state) // expected-error{{sending 'self.state' risks causing data races}}
    // expected-note@-1{{'self'-isolated 'self.state' is captured by a actor-isolated closure. actor-isolated uses in closure may race against later actor-isolated uses}}
  }
}

func takeOnActor(_ ns: NonSendable, on actor: isolated B) {}
func takeOnActorAsync(_ ns: NonSendable, on actor: isolated B) async {}

func nowaitOwnStateOnIsolatedParam(_ b: isolated B) {
  nowait b.take(b.state)
  nowait b.takeAsync(b.state)
  nowait takeOnActor(b.state, on: b)
  nowait takeOnActorAsync(b.state, on: b)
  b.state.x += 1
}

@MainActor
class MainActorHolder {
  var ns = NonSendable()

  func takeSync(_ ns: NonSendable) {}
  func takeAsync(_ ns: NonSendable) async {}

  func nowaitOwnState() {
    nowait self.takeSync(ns)
    nowait self.takeAsync(ns)
    ns.x += 1
  }
}

// Address-only receivers and arguments should report the user's variable name,
// not synthesized '$nowait_base' / '$nowait_arg0'.
protocol MainActorPingable {
  @MainActor func pingSync()
  @MainActor func pingAsync() async
}

extension A {
  func takeGenericAsync<T>(_ t: T) async {}
}

func nowaitGenericBaseSync<T: MainActorPingable>(_ receiver: T) {
  nowait receiver.pingSync() // expected-error{{sending 'receiver' risks causing data races}}
  // expected-note@-1{{'receiver' is captured by a main actor-isolated closure. main actor-isolated uses in closure may race against code in the current isolation context}}
}

func nowaitGenericBaseAsync<T: MainActorPingable>(_ receiver: T) {
  nowait receiver.pingAsync() // expected-error{{sending 'receiver' risks causing data races}}
  // expected-warning@-1{{capture of non-Sendable type 'T.Type' in an isolated closure}}
  // expected-note@-2{{'receiver' is captured by a @concurrent closure. @concurrent uses in closure may race against code in the current isolation context}}
}

func nowaitExistentialBaseSync(_ receiver: any MainActorPingable) {
  nowait receiver.pingSync() // expected-error{{sending 'receiver' risks causing data races}}
  // expected-note@-1{{'receiver' is captured by a @concurrent closure. @concurrent uses in closure may race against code in the current isolation context}}
}

func nowaitGenericArgAsync<T>(_ a: A, _ value: T) {
  nowait a.takeGenericAsync(value) // expected-error{{sending 'value' risks causing data races}}
  // expected-note@-1{{'value' is captured by a @concurrent closure. @concurrent uses in closure may race against code in the current isolation context}}
}
