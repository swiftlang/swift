// RUN: %target-typecheck-verify-swift -target %target-swift-6.2-abi-triple

// REQUIRES: concurrency
// REQUIRES: distributed

// The generic substitutions of a distributed target are recorded and decoded
// as metatypes, value generic parameters and parameter packs are rejected.

import Distributed

typealias DefaultDistributedActorSystem = LocalTestingDistributedActorSystem

struct Vector<let N: Int>: Codable {}

distributed actor Methods {
  distributed func value<let N: Int>(_ v: Vector<N>) {}
  // expected-error@-1 {{value generic parameter 'N' is not supported in distributed instance method 'value'}}

  distributed func pack<each T: Codable>(_ t: repeat each T) {}
  // expected-error@-1 {{parameter pack 'each T' is not supported in distributed instance method 'pack'}}

  // Fine, not distributed
  func local<let N: Int, each T>(_ v: Vector<N>, _ t: repeat each T) {}
}

distributed actor ValueGeneric<let N: Int> {
  distributed func f(_ x: Int) -> Int { N }
  // expected-error@-1 {{value generic parameter 'N' is not supported in distributed instance method 'f'}}

  distributed var v: Int { N }
  // expected-error@-1 {{value generic parameter 'N' is not supported in distributed property 'v'}}

  // Fine, not distributed
  func local() -> Int { N }
}

distributed actor Variadic<each T: Codable> {
  distributed func f(_ x: Int) {}
  // expected-error@-1 {{parameter pack 'each T' is not supported in distributed instance method 'f'}}
}
