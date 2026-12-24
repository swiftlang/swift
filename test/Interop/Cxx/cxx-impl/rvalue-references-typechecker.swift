// `T &&` parameters and `&&`-qualified methods in `@cxx @implementation`
// functions.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}rvalue-references.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_feature_CxxImplementation

import RValueReferences


// A `T &&` parameter is implemented by a `consuming` parameter. The C++ caller
// still owns the argument, so the implementation moves it into the parameter,
// which needs no `@unsafe`.

@cxx @implementation
func readsMovable(consuming m: consuming Movable) -> CInt { return m.value }

@cxx @implementation
func mutatesMovable(consuming m: consuming Movable) -> CInt {
  m.value += 10
  return m.value
}

@cxx @implementation
func forwardsMovable(consuming m: consuming Movable) -> CInt {
  return sinkMovable(consuming: consume m)
}

@cxx @implementation
func readsMoveOnly(consuming m: consuming MoveOnly) -> CInt { return m.value }

@cxx @implementation
func forwardsMoveOnly(consuming m: consuming MoveOnly) -> CInt {
  return sinkMoveOnly(consuming: consume m)
}

@cxx @implementation
func readsTwo(consuming a: consuming Movable, consuming b: consuming MoveOnly)
  -> CInt {
  return a.value + b.value
}

// A trivial argument is copied.

@cxx @implementation
func incrementsInt(consuming x: consuming CInt) -> CInt {
  x += 1
  return x
}

@cxx @implementation
func incrementsTrivial(consuming t: consuming Trivial) -> CInt {
  t.value += 1
  return t.value
}

// A move-only class is moved even if the move is trivial.

@cxx @implementation
func incrementsTrivialMoveOnly(consuming m: consuming TrivialMoveOnly) -> CInt {
  m.value += 1
  return m.value
}

@cxx @implementation
func readsNonEscapableTrivial(consuming n: consuming NonEscapableTrivial)
  -> CInt {
  return n.get()
}

@cxx @implementation
func clearsPointer(consuming p: consuming UnsafeMutablePointer<CInt>!) -> CInt {
  let value = p.pointee
  p = nil
  return value
}

// A foreign reference type is the object itself, as for an lvalue reference.

@cxx @implementation
func readsObject(consuming o: Object) -> CInt { return o.value }

@cxx @implementation
func readsConsumingObject(consuming o: consuming Object) -> CInt {
  return o.value
}

// A `const T &&` parameter is borrowed for the call, like a `const T &`.

@unsafe @cxx @implementation
func readsConstMovable(consuming m: borrowing Movable) -> CInt {
  return m.value
}

@unsafe @cxx @implementation
func readsConstInt(consuming x: borrowing CInt) -> CInt { return copy x }

@unsafe @cxx @implementation
func readsConstNonEscapable(consuming n: borrowing NonEscapable) -> CInt {
  return n.get()
}

// It can be a `Ref<Cell<T>>`, which needs no `@unsafe`.

@cxx @implementation
func readsConstCell(consuming m: Ref<Cell<Movable>>) -> CInt {
  return m.value.value.value
}

// The `consuming:` label tells the overloads apart.

@unsafe @cxx @implementation
func overloaded(_ m: borrowing Movable) -> CInt { return 1 }

@cxx @implementation
func overloaded(consuming m: consuming Movable) -> CInt { return 2 }

@unsafe @cxx @implementation
func lvalueOrRvalue(_ m: inout Movable) -> CInt { return 1 }

@cxx @implementation
func lvalueOrRvalue(consuming m: consuming Movable) -> CInt { return 2 }

@cxx @implementation
func valueOrRvalue(_ m: consuming Movable) -> CInt { return 1 }

@cxx @implementation
func valueOrRvalue(consuming m: consuming Movable) -> CInt { return 2 }

// An explicit C++ name does not need the label. An `inout` parameter
// implements the `T &` overload.

@cxx(explicitlyNamed) @implementation
func renamed(_ m: consuming Movable) -> CInt { return m.value }

@unsafe @cxx(renamedLvalueOrRvalue) @implementation
func lvalueOrRvalueRenamed(_ m: inout Movable) -> CInt { return 1 }

// The `this` of a non-const `&&` method is moved into a `consuming` `self`,
// which needs no `@unsafe`. The `this` of a `const &&` method is used in
// place, as for a `const` method.

extension Widget {
  @cxx @implementation
  consuming func readsThis() -> CInt { return value }

  @cxx @implementation
  consuming func mutatesThis() -> CInt {
    value += 10
    return value
  }

  @cxx @implementation
  consuming func forwardsThis() -> CInt {
    return sinkWidget(consuming: consume self)
  }

  @unsafe @cxx @implementation
  func readsConstThis() -> CInt { return value }

  @unsafe @cxx @implementation
  mutating func addsMovable(consuming m: consuming Movable) -> CInt {
    value += m.value
    return value
  }

  // `self` picks the method of a `const &`/`&&` pair.
  @unsafe @cxx @implementation
  func get() -> CInt { return value }

  @cxx(get) @implementation
  consuming func getConsuming() -> CInt { return value }
}

extension Ref<Cell<Widget>> {
  @cxx @implementation
  func readsConstCellThis() -> CInt { return value.value.value }
}

extension MoveOnly {
  @cxx @implementation
  consuming func readsThis() -> CInt { return value }
}

extension Trivial {
  @cxx @implementation
  consuming func readsThis() -> CInt { return value }
}

extension TrivialMoveOnly {
  @cxx @implementation
  consuming func incrementsThis() -> CInt {
    value += 1
    return value
  }
}

extension NonEscapableTrivial {
  @cxx @implementation
  consuming func readsThis() -> CInt { return get() }
}

// The `this` of a foreign reference type is the object itself.

extension Object {
  @cxx @implementation
  func readsThis() -> CInt { return value }
}

// The C++ name of an `&`/`&&` pair picks the overload by `self`.

extension Pair {
  @unsafe @cxx @implementation
  mutating func pair() -> CInt { return 1 }

  @cxx(pair) @implementation
  consuming func pairConsuming() -> CInt { return 2 }
}

// A virtual method.

extension SinkBase {
  @unsafe @cxx @implementation
  mutating func sinks(consuming m: consuming Movable) -> CInt {
    return base + m.value
  }
}

extension SinkDerived {
  @unsafe @cxx @implementation
  mutating func sinks(consuming m: consuming Movable) -> CInt {
    return base * 2 + sinkMovable(consuming: consume m)
  }
}


// Rejections

// A `T &&` parameter is `consuming`.

// expected-error@+2{{global function 'takesDefault(consuming:)' has a parameter ownership modifier that does not match the declaration in the header}}{{32-32=consuming }}
@cxx @implementation
func takesDefault(consuming m: Movable) -> CInt { return m.value }

// expected-error@+2{{global function 'takesBorrowing(consuming:)' has a parameter ownership modifier that does not match the declaration in the header}}{{34-43=consuming}}
@unsafe @cxx @implementation
func takesBorrowing(consuming m: borrowing Movable) -> CInt { return m.value }

// expected-error@+2{{global function 'takesInout(consuming:)' of type '(inout Movable) -> CInt' (aka '(inout Movable) -> Int32') does not match type '(consuming Movable) -> CInt' (aka '(consuming Movable) -> Int32') declared by the header}}
@unsafe @cxx @implementation
func takesInout(consuming m: inout Movable) -> CInt { return m.value }

// expected-error@+2{{global function 'takesOwned(consuming:)' cannot implement C++ function 'takesOwned' because parameter 'm' of non-trivial C++ class type is '__owned'}}
@cxx @implementation
func takesOwned(consuming m: __owned Movable) -> CInt { return m.value }

// expected-error@+2{{global function 'takesNotMovable(consuming:)' cannot implement C++ function 'takesNotMovable' because parameter 'n' is consumed, but its C++ class type 'NotMovable' cannot be moved implicitly}}
@cxx @implementation
func takesNotMovable(consuming n: consuming NotMovable) -> CInt {
  return n.value
}

// expected-error@+2{{global function 'takesNonEscapable(consuming:)' cannot implement C++ function 'takesNonEscapable' because parameter 'n' is consumed, but its C++ class type 'NonEscapable' is non-escapable, which is not yet supported}}
@cxx @implementation
func takesNonEscapable(consuming n: consuming NonEscapable) -> CInt {
  return n.get()
}

// expected-error@+2{{global function 'takesExplicitMoveOnly(consuming:)' cannot implement C++ function 'takesExplicitMoveOnly' because parameter 'm' is consumed, but its C++ class type 'ExplicitMoveOnly' cannot be moved implicitly}}
@cxx @implementation
func takesExplicitMoveOnly(consuming m: consuming ExplicitMoveOnly) -> CInt {
  return m.value
}

// A Swift caller would destroy the resource again after the call.

// expected-error@+2{{global function 'takesResource(consuming:)' cannot implement C++ function 'takesResource' because parameter 'r' is consumed, but its C++ class type 'Resource' has a 'destroy:' function, which is not yet supported}}
@cxx @implementation
func takesResource(consuming r: consuming Resource) -> CInt { return r.value }

// expected-error@+2{{global function 'takesResourceHolder(consuming:)' cannot implement C++ function 'takesResourceHolder' because parameter 'h' is consumed, but its C++ class type 'ResourceHolder' has a 'destroy:' function, which is not yet supported}}
@cxx @implementation
func takesResourceHolder(consuming h: consuming ResourceHolder) -> CInt {
  return h.value
}

// expected-error@+2{{global function 'takesCell(consuming:)' of type '(Ref<MutableCell<Movable>>) -> CInt' (aka '(Ref<MutableCell<Movable>>) -> Int32') does not match type '(consuming Movable) -> CInt' (aka '(consuming Movable) -> Int32') declared by the header}}
@cxx @implementation
func takesCell(consuming m: Ref<MutableCell<Movable>>) -> CInt { return 0 }

// expected-error@+2{{global function 'takesConstCell(consuming:)' of type '(Ref<Cell<Movable>>) -> CInt' (aka '(Ref<Cell<Movable>>) -> Int32') does not match type '(consuming Movable) -> CInt' (aka '(consuming Movable) -> Int32') declared by the header}}
@cxx @implementation
func takesConstCell(consuming m: Ref<Cell<Movable>>) -> CInt { return 0 }

// The imported function has a `consuming:` argument label.

// expected-error@+1{{could not find imported function 'takesWithoutLabel' matching global function 'takesWithoutLabel'; make sure you import the module or header that declares it}}
@cxx @implementation
func takesWithoutLabel(_ m: consuming Movable) -> CInt { return m.value }

// Without the label, the overloads of an explicit C++ name can have the same
// signature in Swift.

// expected-error@+1{{global function 'valueOrRvalueRenamed' could implement any of several imported overloads of 'renamedValueOrRvalue' that have the same signature in Swift}}
@cxx(renamedValueOrRvalue) @implementation
func valueOrRvalueRenamed(_ m: consuming Movable) -> CInt { return m.value }

// expected-error@+1{{global function 'constOrRvalueRenamed' could implement any of several imported overloads of 'renamedConstOrRvalue' that have the same signature in Swift}}
@unsafe @cxx(renamedConstOrRvalue) @implementation
func constOrRvalueRenamed(_ m: borrowing Movable) -> CInt { return m.value }

// The `&&` method of an `&`/`&&` pair is not found by its Swift name.

extension Pair {
  // expected-error@+1{{could not find imported function 'pairConsuming' matching instance method 'pairConsuming()'; make sure you import the module or header that declares it}}
  @cxx @implementation
  consuming func pairConsuming() -> CInt { return 2 }
}

// A `const T &&` parameter is `borrowing`, and `@unsafe`.

// expected-error@+2{{global function 'readsConstConsuming(consuming:)' cannot implement C++ function 'readsConstConsuming' because parameter 'm' must be 'borrowing' to match a C++ 'const' reference}}{{39-48=borrowing}}
@unsafe @cxx @implementation
func readsConstConsuming(consuming m: consuming Movable) -> CInt {
  return m.value
}

// expected-error@+2{{global function 'readsConstDefault(consuming:)' cannot implement C++ function 'readsConstDefault' because parameter 'm' must be 'borrowing' to match a C++ 'const' reference}}{{37-37=borrowing }}
@unsafe @cxx @implementation
func readsConstDefault(consuming m: Movable) -> CInt { return m.value }

// expected-error@+2{{global function 'readsConstWithoutUnsafe(consuming:)' must be marked '@unsafe' to implement C++ function 'readsConstWithoutUnsafe'}}
@cxx @implementation
func readsConstWithoutUnsafe(
  consuming m: borrowing Movable // expected-note{{C++ callers may modify parameter 'm' through another reference during the call}}
) -> CInt {
  return m.value
}

// expected-error@+2{{global function 'readsConstMutableCell(consuming:)' of type '(Ref<MutableCell<Movable>>) -> CInt' (aka '(Ref<MutableCell<Movable>>) -> Int32') does not match type '(Movable) -> CInt' (aka '(Movable) -> Int32') declared by the header}}
@cxx @implementation
func readsConstMutableCell(consuming m: Ref<MutableCell<Movable>>) -> CInt {
  return 0
}

// An rvalue reference result is not supported.

// expected-error@+2{{global function 'returnsRvalueRef()' cannot implement C++ function 'returnsRvalueRef' because rvalue reference return types are not yet supported}}
@cxx @implementation
func returnsRvalueRef() -> UnsafeMutablePointer<Movable> { fatalError() }

// The `this` of a non-const `&&` method of a value type is `consuming`, and
// only that `this`.

extension Rejections {
  // expected-error@+2{{instance method 'defaultThis()' should be 'consuming' to match non-'const' '&&'-qualified instance method declared by the header}}{{3-3=consuming }}
  @cxx @implementation
  func defaultThis() -> CInt { return value }

  // expected-error@+2{{instance method 'mutatingThis()' should be 'consuming' to match non-'const' '&&'-qualified instance method declared by the header}}{{3-11=consuming}}
  @cxx @implementation
  mutating func mutatingThis() -> CInt { return value }

  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'consuming'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx @implementation
  consuming func consumingConstThis() -> CInt { return value }

  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'consuming'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx @implementation
  consuming func consumingLvalueThis() -> CInt { return value }

  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'consuming'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx @implementation
  consuming func consumingThis() -> CInt { return value }

  // Both methods of a `const &`/`const &&` pair take `self` in place.
  // expected-error@+1{{instance method 'constPair()' could implement any of several imported overloads of 'constPair' that have the same signature in Swift}}
  @unsafe @cxx @implementation
  func constPair() -> CInt { return value }
}

extension Ref<Cell<Rejections>> {
  // expected-error@+2{{instance method 'cellThis()' should be declared 'consuming' in an extension of 'Rejections' to match non-'const' '&&'-qualified instance method declared by the header}}
  @cxx @implementation
  func cellThis() -> CInt { return 0 }
}

extension Ref<MutableCell<Rejections>> {
  // expected-error@+2{{instance method 'mutableCellThis()' should be declared 'consuming' in an extension of 'Rejections' to match non-'const' '&&'-qualified instance method declared by the header}}
  @cxx @implementation
  func mutableCellThis() -> CInt { return 0 }

  // expected-error@+2{{instance method 'mutableCellConstThis()' should be declared in an extension of a 'Ref' of a 'Cell' to match 'const' instance method declared by the header}}
  @cxx @implementation
  func mutableCellConstThis() -> CInt { return 0 }
}

extension NotMovable {
  // expected-error@+2{{instance method 'readsThis()' cannot implement C++ function 'readsThis' because 'self' is consumed, but its C++ class type 'NotMovable' cannot be moved implicitly}}
  @cxx @implementation
  consuming func readsThis() -> CInt { return value }
}

extension Resource {
  // expected-error@+2{{instance method 'readsThis()' cannot implement C++ function 'readsThis' because 'self' is consumed, but its C++ class type 'Resource' has a 'destroy:' function, which is not yet supported}}
  @cxx @implementation
  consuming func readsThis() -> CInt { return value }
}

// Only a method has a `this` to consume, not a function that `swift_name`
// imports as one.

extension Widget {
  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'consuming'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx(widgetPointer) @implementation
  consuming func readsPointer() -> CInt { return value }

  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'consuming'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx(widgetRvalue) @implementation
  consuming func readsRvalue() -> CInt { return value }
}

extension NonEscapable {
  // expected-error@+2{{instance method 'readsThis()' cannot implement C++ function 'readsThis' because 'self' is consumed, but its C++ class type 'NonEscapable' is non-escapable, which is not yet supported}}
  @cxx @implementation
  consuming func readsThis() -> CInt { return get() }
}

extension Object {
  // expected-error@+2{{instance method cannot be marked '@cxx' because 'self' is 'consuming'; a C++ method receives 'this' from its caller, so the implementation must take 'self' with default ownership}}
  @cxx @implementation
  consuming func readsConsumingThis() -> CInt { return value }
}
