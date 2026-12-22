// RUN: %target-swift-frontend -emit-sil -enable-experimental-feature SingleYieldFunctions -verify %s -o /dev/null

// REQUIRES: swift_feature_SingleYieldFunctions

struct Failure: Error {}

func mayFail() throws {}

func throwBeforeYield(_ fail: Bool) throws -> yield Int {
  if fail {
    throw Failure()
  }
  try mayFail()
  yield 1
}

func throwAfterYield() throws -> yield Int {
  yield 1 // expected-note {{function yields here}}
  throw Failure() // expected-error {{cannot throw after the function yields}}
}

func tryAfterYield() throws -> yield Int {
  yield 1 // expected-note {{function yields here}}
  try mayFail() // expected-error {{cannot throw after the function yields}}
}

func throwOnOnePathAfterYield(_ fail: Bool) throws -> yield Int {
  yield 1 // expected-note {{function yields here}}
  if fail {
    throw Failure() // expected-error {{cannot throw after the function yields}}
  }
}

func handledAfterYield() throws -> yield Int {
  yield 1
  do {
    try mayFail()
  } catch {}
}

struct Holder {
  var value = 0

  mutating func mutable() throws -> yield inout Int {
    try mayFail()
    yield &value // expected-note {{function yields here}}
    try mayFail()
  } // expected-error {{cannot throw after the function yields}}
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-experimental-feature SingleYieldFunctions -verify %s -o /dev/null
