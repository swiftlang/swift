// The move checker treats a `consuming` parameter of non-trivial C++ class type
// like any other `consuming` parameter.

// RUN: %target-swift-emit-sil -verify \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -I %S%{fs-sep}Inputs \
// RUN:   %s -o /dev/null

// REQUIRES: swift_feature_CxxImplementation

import Consuming

@cxx @implementation
func consumesMoveOnlyTwice(_ m: consuming MoveOnly) -> Int32 { // expected-error {{'m' consumed more than once}}
  sinkMoveOnly(m) // expected-note {{consumed here}}
  sinkMoveOnly(m) // expected-note {{consumed again here}}
  return 0
}

@cxx @implementation
func usesMoveOnlyAfterConsume(_ m: consuming MoveOnly) -> Int32 { // expected-error {{'m' used after consume}}
  sinkMoveOnly(m) // expected-note {{consumed here}}
  return m.value // expected-note {{used here}}
}

@cxx @implementation
func reassignsConsumedMoveOnly(_ m: consuming MoveOnly) -> Int32 {
  sinkMoveOnly(m)
  m = MoveOnly(3)
  return m.value
}
