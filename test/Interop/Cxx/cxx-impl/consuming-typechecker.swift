// `consuming` and `borrowing` parameters of non-trivial C++ class types in
// `@cxx @implementation` functions.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}consuming.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_feature_CxxImplementation

import Consuming


// A `consuming` parameter owns its value, so the implementation may mutate and
// consume it. This is the only way to take a move-only class by value.

@cxx @implementation
func consumesTracked(_ t: consuming Tracked) -> Int32 { return t.value }

@cxx @implementation
func consumesMovable(_ m: consuming Movable) -> Int32 { return m.value }

@cxx @implementation
func consumesMoveOnly(_ m: consuming MoveOnly) -> Int32 { return m.value }

@cxx @implementation
func mutatesConsumedMoveOnly(_ m: consuming MoveOnly) -> Int32 {
  m.value += 1
  return m.value
}

@cxx @implementation
func sinksConsumedMoveOnly(_ m: consuming MoveOnly) -> Int32 {
  let v = m.value
  sinkMoveOnly(m)
  return v
}

// A trivial class needs no move, so it can be non-escapable.

@cxx @implementation
func consumesNonEscapableTrivial(_ n: consuming NonEscapableTrivial) -> Int32 {
  return n.get()
}

// A copyable class that cannot be consumed can still be taken with default
// ownership.

@cxx @implementation
func takesDeletedMove(_ d: DeletedMove) -> Int32 { return d.value }

@cxx @implementation
func takesNonEscapable(_ n: NonEscapable) -> Int32 { return n.get() }


// Rejections

// The callee destroys a non-trivial argument under the Microsoft ABI, which a
// `borrowing` parameter would not do.

// expected-error@+2{{global function 'takesTrackedBorrowing' cannot implement C++ function 'takesTrackedBorrowing' because parameter 't' of non-trivial C++ class type is 'borrowing'}}
@cxx @implementation
func takesTrackedBorrowing(_ t: borrowing Tracked) -> Int32 { return t.value }

// expected-error@+2{{global function 'takesMoveOnlyBorrowing' cannot implement C++ function 'takesMoveOnlyBorrowing' because parameter 'm' of non-trivial C++ class type is 'borrowing'}}
@cxx @implementation
func takesMoveOnlyBorrowing(_ m: borrowing MoveOnly) -> Int32 { return m.value }

// `__owned` would destroy an argument that the caller also destroys under the
// Itanium ABI.

// expected-error@+2{{global function 'takesTrackedOwned' cannot implement C++ function 'takesTrackedOwned' because parameter 't' of non-trivial C++ class type is '__owned'}}
@cxx @implementation
func takesTrackedOwned(_ t: __owned Tracked) -> Int32 { return t.value }

// expected-error@+2{{global function 'takesMoveOnlyOwned' cannot implement C++ function 'takesMoveOnlyOwned' because parameter 'm' of non-trivial C++ class type is '__owned'}}
@cxx @implementation
func takesMoveOnlyOwned(_ m: __owned MoveOnly) -> Int32 { return m.value }

// A consumed argument is moved out of the caller's temporary, which needs a
// class that C++ can initialize from an rvalue.

// expected-error@+2{{global function 'consumesDeletedMove' cannot implement C++ function 'consumesDeletedMove' because parameter 'd' is consumed, but its C++ class type 'DeletedMove' cannot be moved implicitly}}
@cxx @implementation
func consumesDeletedMove(_ d: consuming DeletedMove) -> Int32 { return d.value }

// expected-error@+2{{global function 'consumesExplicitCopy' cannot implement C++ function 'consumesExplicitCopy' because parameter 'e' is consumed, but its C++ class type 'ExplicitCopy' cannot be moved implicitly}}
@cxx @implementation
func consumesExplicitCopy(_ e: consuming ExplicitCopy) -> Int32 { return e.value }

// expected-error@+2{{global function 'consumesNonConstCopy' cannot implement C++ function 'consumesNonConstCopy' because parameter 'n' is consumed, but its C++ class type 'NonConstCopy' cannot be moved implicitly}}
@cxx @implementation
func consumesNonConstCopy(_ n: consuming NonConstCopy) -> Int32 { return n.value }

// expected-error@+2{{global function 'consumesExplicitMove' cannot implement C++ function 'consumesExplicitMove' because parameter 'e' is consumed, but its C++ class type 'ExplicitMove' cannot be moved implicitly}}
@cxx @implementation
func consumesExplicitMove(_ e: consuming ExplicitMove) -> Int32 { return e.value }

// Moving a non-escapable class is not supported yet.

// expected-error@+2{{global function 'consumesNonEscapable' cannot implement C++ function 'consumesNonEscapable' because parameter 'n' is consumed, but its C++ class type 'NonEscapable' is non-escapable, which is not yet supported}}
@cxx @implementation
func consumesNonEscapable(_ n: consuming NonEscapable) -> Int32 { return n.get() }

// expected-error@+2{{global function 'consumesNonEscapableMoveOnly' cannot implement C++ function 'consumesNonEscapableMoveOnly' because parameter 'n' is consumed, but its C++ class type 'NonEscapableMoveOnly' is non-escapable, which is not yet supported}}
@cxx @implementation
func consumesNonEscapableMoveOnly(_ n: consuming NonEscapableMoveOnly) -> Int32 {
  return n.get()
}

// A C++ `const` reference is borrowed for the call, so it must be spelled
// `borrowing`, not `consuming`.

// expected-error@+2{{global function 'readsTrackedConsuming' cannot implement C++ function 'readsTrackedConsuming' because parameter 't' must be 'borrowing' to match a C++ 'const' reference}}{{33-42=borrowing}}
@unsafe @cxx @implementation
func readsTrackedConsuming(_ t: consuming Tracked) -> Int32 { return t.value }

// expected-error@+2{{global function 'readsMoveOnlyConsuming' cannot implement C++ function 'readsMoveOnlyConsuming' because parameter 'm' must be 'borrowing' to match a C++ 'const' reference}}{{34-43=borrowing}}
@unsafe @cxx @implementation
func readsMoveOnlyConsuming(_ m: consuming MoveOnly) -> Int32 { return m.value }
