// RUN: %target-run-simple-swift(-I %S/Inputs -Xfrontend -cxx-interoperability-mode=default) | %FileCheck %s
// RUN: %target-run-simple-swift(-I %S/Inputs -Xfrontend -cxx-interoperability-mode=default -O) | %FileCheck %s
//
// REQUIRES: executable_test
// REQUIRES: OS=windows-msvc
//
// The MSVC ABI passes small C++ classes with a trivial copy constructor and a
// non-trivial destructor in registers, and destroys by-value parameters of them
// in the callee. Swift imports them as address-only types, which are passed in
// registers to C++ functions, and destroyed exactly once per value.
// https://github.com/swiftlang/swift/issues/67288

import CustomDestructorsTrivialAbi

@inline(never)
func scopeExit() {
  var d = TrivialAbiUserDtor()
  d.value = 1
}

@inline(never)
func implicitDestructor() {
  var d = TrivialAbiImplicitDtor(member: TrivialAbiUserDtor(2))
  d.member.value = 20
}

@inline(never)
func inheritedProtectedDestructor() {
  var d = TrivialAbiInheritsProtectedDtor()
  d.inDerived = 3
}

@inline(never)
func destroyCopy(of original: TrivialAbiUserDtor) {
  var copy = original
  copy.value = 40
}

@inline(never)
func copiedValue() {
  let original = TrivialAbiUserDtor(4)
  destroyCopy(of: original)
  observe(original.value)
}

@inline(never)
func assignment() {
  var d = TrivialAbiUserDtor(5)
  d = TrivialAbiUserDtor(50)
  observe(d.value)
}

@inline(never)
func parameterDestroyedInCallee() {
  var d = TrivialAbiUserDtor(6)
  takeTrivialAbiParamByValue(d)
  d.value = 60
  observe(d.value)
}

@inline(never)
func optionalPayload() {
  var o: TrivialAbiUserDtor? = TrivialAbiUserDtor(7)
  o = nil
  observe(0)
}

@_semantics("optimize.sil.specialize.generic.never")
@inline(never)
@_optimize(none)
func genericDestroy<T>(_ value: consuming T) {}

struct SwiftWrapper {
  var inner: TrivialAbiUserDtor
  var other: Int32
}

@inline(never)
func swiftStructField() {
  var w = SwiftWrapper(inner: TrivialAbiUserDtor(9), other: 0)
  w.other = 90
  observe(w.other)
}

@inline(never)
func consumeUsingFirstField(_ x: consuming TrivialAbiTwoFields) -> Int32 {
  return x.first
}

@inline(never)
func consumingParameter() {
  observe(consumeUsingFirstField(TrivialAbiTwoFields(10, 100)))
}

@inline(never)
func memberwiseInitializer() {
  let a = TrivialAbiAggregate(member: TrivialAbiUserDtor(11))
  observe(a.member.value)
}

@inline(never)
func arrayElements() {
  var array = [TrivialAbiUserDtor(12)]
  array.append(TrivialAbiUserDtor(13))
  observe(Int32(array.count))
}

scopeExit()
// CHECK:      ~TrivialAbiUserDtor(1)

implicitDestructor()
// CHECK-NEXT: ~TrivialAbiUserDtor(20)

inheritedProtectedDestructor()
// CHECK-NEXT: ~TrivialAbiProtectedDtorBase(111)

copiedValue()
// CHECK-NEXT: ~TrivialAbiUserDtor(40)
// CHECK-NEXT: observe(4)
// CHECK-NEXT: ~TrivialAbiUserDtor(4)

assignment()
// CHECK-NEXT: ~TrivialAbiUserDtor(5)
// CHECK-NEXT: observe(50)
// CHECK-NEXT: ~TrivialAbiUserDtor(50)

parameterDestroyedInCallee()
// CHECK-NEXT: takeByValue(6)
// CHECK-NEXT: ~TrivialAbiUserDtor(6)
// CHECK-NEXT: observe(60)
// CHECK-NEXT: ~TrivialAbiUserDtor(60)

optionalPayload()
// CHECK-NEXT: ~TrivialAbiUserDtor(7)
// CHECK-NEXT: observe(0)

// Destroyed through the value witness table.
genericDestroy(TrivialAbiUserDtor(8))
// CHECK-NEXT: ~TrivialAbiUserDtor(8)

swiftStructField()
// CHECK-NEXT: observe(90)
// CHECK-NEXT: ~TrivialAbiUserDtor(9)

consumingParameter()
// CHECK-NEXT: ~TrivialAbiTwoFields(10, 100)
// CHECK-NEXT: observe(10)

memberwiseInitializer()
// CHECK-NEXT: observe(11)
// CHECK-NEXT: ~TrivialAbiAggregate(11)
// CHECK-NEXT: ~TrivialAbiUserDtor(11)

arrayElements()
// CHECK-NEXT: observe(2)
// CHECK-NEXT: ~TrivialAbiUserDtor(12)
// CHECK-NEXT: ~TrivialAbiUserDtor(13)

observe(-1)
// CHECK-NEXT: observe(-1)
