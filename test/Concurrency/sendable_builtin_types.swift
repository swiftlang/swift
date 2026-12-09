// RUN: %target-swift-frontend -typecheck -swift-version 6 -parse-stdlib -verify %s

// REQUIRES: concurrency

// Like userland types, builtin types should only be Sendable by conscious decision:
// plain values (integers, floats, pack indices) and references to actors,
// executors, and continuations are all value types and therefore Sendable
// vectors and fixed arrays are Sendable only if their element is, and everything
// else is non-Sendable, so types that store them must opt into Sendable explicitly.
//
// The experimental Builtin.Borrow is covered by sendable_builtin_borrow.swift.

import Swift

///////////////////////////////////////////////
// MARK: Reference-y builtins (non-Sendable) //
///////////////////////////////////////////////

struct HoldsNativeObject: Sendable {
  var x: Builtin.NativeObject // expected-error {{stored property 'x' of 'Sendable'-conforming struct 'HoldsNativeObject' has non-Sendable type 'Builtin.NativeObject'}}
}

struct HoldsBridgeObject: Sendable {
  var x: Builtin.BridgeObject // expected-error {{stored property 'x' of 'Sendable'-conforming struct 'HoldsBridgeObject' has non-Sendable type 'Builtin.BridgeObject'}}
}

struct HoldsRawPointer: Sendable {
  var x: Builtin.RawPointer // expected-error {{stored property 'x' of 'Sendable'-conforming struct 'HoldsRawPointer' has non-Sendable type 'Builtin.RawPointer'}}
}

struct HoldsJob: Sendable {
  var x: Builtin.Job // expected-error {{stored property 'x' of 'Sendable'-conforming struct 'HoldsJob' has non-Sendable type 'Builtin.Job'}}
}

struct HoldsUnsafeValueBuffer: Sendable {
  var x: Builtin.UnsafeValueBuffer // expected-error {{stored property 'x' of 'Sendable'-conforming struct 'HoldsUnsafeValueBuffer' has non-Sendable type 'Builtin.UnsafeValueBuffer'}}
}

/////////////////////////////////////
// MARK: Value builtins (Sendable) //
/////////////////////////////////////

struct HoldsInt: Sendable {
  var x: Builtin.Int64
}

struct HoldsWord: Sendable {
  var x: Builtin.Word
}

struct HoldsFloat: Sendable {
  var x: Builtin.FPIEEE64
}

struct HoldsExecutor: Sendable {
  var x: Builtin.Executor
}

struct HoldsRawUnsafeContinuation: Sendable {
  var x: Builtin.RawUnsafeContinuation
}

/////////////////////////////////
// MARK: Vectors (conditional) //
/////////////////////////////////

struct HoldsIntVector: Sendable {
  var x: Builtin.Vec4xInt32
}

struct HoldsPointerVector: Sendable {
  var x: Builtin.Vec2xRawPointer // expected-error {{stored property 'x' of 'Sendable'-conforming struct 'HoldsPointerVector' has non-Sendable type 'Builtin.Vec2xRawPointer'}}
}
