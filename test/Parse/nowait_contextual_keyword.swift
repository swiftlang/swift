// RUN: %if swift_feature_OnewayCalls %{ %target-typecheck-verify-swift -target %target-swift-6.2-abi-triple -enable-experimental-feature OnewayCalls -verify-additional-prefix feature- %}
// RUN: %target-typecheck-verify-swift -target %target-swift-6.2-abi-triple -verify-additional-prefix nofeature-

// REQUIRES: concurrency

// Ensure we parse the 'nowait' keyword contextually, and that calling methods called 'nowait' still works.
// Also verify compiler without the experimental feature keeps its unchanged behavior.

func nowait(_ x: Int) {} // expected-nofeature-note{{found this candidate}}
func nowait(_ body: () -> Void) {} // expected-nofeature-note{{found this candidate}}

struct Channel {
  func nowait(_ x: Int) {}
}

actor Logger {
  func log() {} // expected-nofeature-note{{calls to instance method 'log()' from outside of its actor context are implicitly asynchronous}}
}

func callsOfFunctionsNamedNowait(_ channel: Channel) {
  nowait(1)
  channel.nowait(2)
  nowait { }
  let closure: (Int) -> Int = { nowait in nowait }
  _ = closure(3)
}

func variableNamedNowait() {
  var nowait = 1
  nowait = 2
  print(nowait)
  let value = nowait
  print(value)
}

func nowaitKeyword(_ logger: Logger) {
  // expected-feature-error@+4:3{{'nowait' calls are not supported yet}}
  // expected-nofeature-error@+3:3{{ambiguous use of 'nowait'}}
  // expected-nofeature-error@+2:9{{consecutive statements on a line must be separated by ';'}}
  // expected-nofeature-error@+1:17{{call to actor-isolated instance method 'log()' in a synchronous nonisolated context}}
  nowait logger.log()
}
