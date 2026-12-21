// Non-trivial C++ classes as parameter and result types of
// `@cxx @implementation` functions and methods.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -I %S/Inputs

// REQUIRES: swift_feature_CxxImplementation

import NonTrivial


// A non-trivial C++ class is representable in C++ as a parameter and as a
// result. C++ passes the argument as a temporary that the caller may destroy,
// so the implementation borrows it and copies only when it needs its own
// value.

@cxx @implementation
func takesTracked(_ t: Tracked) -> Int32 { return t.value }

@cxx @implementation
func takesTwoTracked(_ a: Tracked, _ b: Tracked) -> Int32 { return a.value + b.value }

@cxx @implementation
func copiesTracked(_ t: Tracked) -> Int32 {
  var copy = t
  copy.value += 100
  return copy.value
}

@cxx @implementation
func returnsTracked(_ v: Int32) -> Tracked { return Tracked(v) }

@cxx @implementation
func passesThroughTracked(_ t: Tracked) -> Tracked { return t }

@cxx @implementation
func takesMovable(_ m: Movable) -> Int32 { return m.value }

@cxx @implementation
func returnsMovable(_ v: Int32) -> Movable { return Movable(v) }

// A move-only class can be returned. It cannot be taken by value: its
// parameter needs an explicit ownership modifier, and those are rejected on a
// by-value parameter.

@cxx @implementation
func returnsMoveOnly(_ v: Int32) -> MoveOnly { return MoveOnly(v) }

@cxx @implementation
func takesPolymorphic(_ p: Polymorphic) -> Int32 { return p.value + p.tag() }


// Methods

extension Box {
  @unsafe @cxx @implementation
  func take(_ t: Tracked) -> Int32 { return base + t.value }

  @unsafe @cxx @implementation
  mutating func add(_ t: Tracked) -> Int32 {
    base += t.value
    return base
  }

  @unsafe @cxx @implementation
  func produce() -> Tracked { return Tracked(base) }

  @cxx @implementation
  static func wrap(_ v: Int32) -> Tracked { return Tracked(v) }
}


// References

@unsafe @cxx @implementation
func readTracked(_ t: borrowing Tracked) -> Int32 { return t.value }

@unsafe @cxx @implementation
func readMoveOnly(_ m: borrowing MoveOnly) -> Int32 { return m.value }

@unsafe @cxx @implementation
func bumpTracked(_ t: inout Tracked) { t.value += 1 }

@unsafe @cxx @implementation
func assignTracked(_ dst: inout Tracked, _ src: borrowing Tracked) {
  dst = copy src
}


// Rejections

// expected-error@+2{{global function 'takesTrackedBorrowing' cannot implement C++ function 'takesTrackedBorrowing' because parameter 't' of non-trivial C++ class type is 'borrowing'}}
@cxx @implementation
func takesTrackedBorrowing(_ t: borrowing Tracked) -> Int32 { return t.value }

// expected-error@+2{{global function 'takesTrackedConsuming' cannot implement C++ function 'takesTrackedConsuming' because parameter 't' of non-trivial C++ class type is 'consuming'}}
@cxx @implementation
func takesTrackedConsuming(_ t: consuming Tracked) -> Int32 { return t.value }

// expected-error@+2{{global function 'takesMoveOnlyBorrowing' cannot implement C++ function 'takesMoveOnlyBorrowing' because parameter 'm' of non-trivial C++ class type is 'borrowing'}}
@cxx @implementation
func takesMoveOnlyBorrowing(_ m: borrowing MoveOnly) -> Int32 { return m.value }

// expected-error@+2{{global function 'takesMoveOnlyConsuming' cannot implement C++ function 'takesMoveOnlyConsuming' because parameter 'm' of non-trivial C++ class type is 'consuming'}}
@cxx @implementation
func takesMoveOnlyConsuming(_ m: consuming MoveOnly) -> Int32 { return m.value }

// expected-error@+2{{global function 'consumesTrackedRef' cannot implement C++ function 'consumesTrackedRef' because parameter 't' must be 'borrowing' to match a C++ 'const' reference}}{{30-39=borrowing}}
@unsafe @cxx @implementation
func consumesTrackedRef(_ t: consuming Tracked) -> Int32 { return t.value }

// expected-error@+2{{global function 'consumesMoveOnlyRef' cannot implement C++ function 'consumesMoveOnlyRef' because parameter 'm' must be 'borrowing' to match a C++ 'const' reference}}{{31-40=borrowing}}
@unsafe @cxx @implementation
func consumesMoveOnlyRef(_ m: consuming MoveOnly) -> Int32 { return m.value }
