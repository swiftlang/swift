// RUN: %target-run-simple-swift(-I %S/Inputs -Xfrontend -cxx-interoperability-mode=default) | %FileCheck %s
// RUN: %target-run-simple-swift(-I %S/Inputs -Xfrontend -cxx-interoperability-mode=default -O) | %FileCheck %s
//
// REQUIRES: executable_test
//
// Swift imports C++ classes with the trivial_abi attribute as address-only
// types, which are passed in registers to and from C++ functions. They are
// moved bitwise, copied with their C++ copy constructor, and destroyed with
// their C++ destructor exactly once per value.

import TrivialAbiAttribute

@inline(never)
func observeMutatedCopy(of original: TrivialABICopyable) {
  var copy = original
  copy.value += 10
  observe(copy.value)
}

@inline(never)
func passCopyToCxx() {
  var c = TrivialABICopyable(3)
  takeCopyableByValue(c)
  c.value = 30
  observe(c.value)
}

@inline(never)
func passTemporaryToCxx() {
  takeCopyableByValue(TrivialABICopyable(5))
}

@inline(never)
func returnFromCxx() {
  let r = returnCopyableByValue(6)
  observe(r.value)
}

@_semantics("optimize.sil.specialize.generic.never")
@inline(never)
@_optimize(none)
func genericCopy<T>(_ value: T) -> T {
  return value
}

@inline(never)
func observeGenericCopy(of original: TrivialABICopyable) {
  let copy = genericCopy(original)
  observe(copy.value)
}

@_semantics("optimize.sil.specialize.generic.never")
@inline(never)
@_optimize(none)
func genericDestroy<T>(_ value: consuming T) {}

@inline(never)
func passMoveOnlyToCxx() {
  let m = TrivialABIMoveOnly(10)
  takeMoveOnlyByValue(m)
  observe(0)
}

@inline(never)
func moveOnlyScopeExit() {
  let m = TrivialABIMoveOnly(11)
  observe(m.value)
}

@inline(never)
func observeMutatedDerivedCopy(of original: DerivesFromTrivialABI) {
  var copy = original
  copy.extra = 1
  observe(copy.value + copy.extra)
}

// C++ calls a Swift closure, which receives the argument in a register.
@inline(never)
func passClosureToCxx() {
  callWithCopyable { c in observe(c.value) }
  observe(0)
}

// C++ calls a Swift closure, which returns the result in a register.
@inline(never)
func returnFromClosureToCxx() {
  observe(callCopyableProducer { TrivialABICopyable(21) })
}

observeMutatedCopy(of: TrivialABICopyable(1))
// CHECK:      copy(1 -> 2)
// CHECK-NEXT: observe(12)
// CHECK-NEXT: ~TrivialABICopyable(12)
// CHECK-NEXT: ~TrivialABICopyable(1)

passCopyToCxx()
// CHECK-NEXT: copy(3 -> 4)
// CHECK-NEXT: takeCopyableByValue(4)
// CHECK-NEXT: ~TrivialABICopyable(4)
// CHECK-NEXT: observe(30)
// CHECK-NEXT: ~TrivialABICopyable(30)

passTemporaryToCxx()
// CHECK-NEXT: takeCopyableByValue(5)
// CHECK-NEXT: ~TrivialABICopyable(5)

returnFromCxx()
// CHECK-NEXT: observe(6)
// CHECK-NEXT: ~TrivialABICopyable(6)

// Copied through the value witness table.
observeGenericCopy(of: TrivialABICopyable(7))
// CHECK-NEXT: copy(7 -> 8)
// CHECK-NEXT: observe(8)
// CHECK-NEXT: ~TrivialABICopyable(8)
// CHECK-NEXT: ~TrivialABICopyable(7)

// Destroyed through the value witness table.
genericDestroy(TrivialABICopyable(9))
// CHECK-NEXT: ~TrivialABICopyable(9)

passMoveOnlyToCxx()
// CHECK-NEXT: takeMoveOnlyByValue(10)
// CHECK-NEXT: ~TrivialABIMoveOnly(10)
// CHECK-NEXT: observe(0)

moveOnlyScopeExit()
// CHECK-NEXT: observe(11)
// CHECK-NEXT: ~TrivialABIMoveOnly(11)

// The base class's copy constructor and destructor run for each value.
observeMutatedDerivedCopy(of: DerivesFromTrivialABI(12))
// CHECK-NEXT: copy(12 -> 13)
// CHECK-NEXT: observe(14)
// CHECK-NEXT: ~TrivialABICopyable(13)
// CHECK-NEXT: ~TrivialABICopyable(12)

passClosureToCxx()
// CHECK-NEXT: observe(20)
// CHECK-NEXT: ~TrivialABICopyable(20)
// CHECK-NEXT: observe(0)

returnFromClosureToCxx()
// CHECK-NEXT: ~TrivialABICopyable(21)
// CHECK-NEXT: observe(21)

observe(-1)
// CHECK-NEXT: observe(-1)
