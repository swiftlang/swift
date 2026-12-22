// C++ reference and `__single` pointer parameters spelled as a `Ref` of a
// `MutableCell` or of a `Cell`.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}cells.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_Lifetimes

import Cells


// `T &` is implemented by a `Ref<MutableCell<T>>`, `const T &` by a
// `Ref<Cell<T>>`, without `@unsafe`.

@cxx @implementation
func observe(_ a: Ref<MutableCell<CInt>>, _ b: Ref<MutableCell<CInt>>)
    -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

@cxx @implementation
func readTwice(_ a: Ref<Cell<CInt>>, _ b: Ref<MutableCell<CInt>>)
    -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

@cxx @implementation
func observeGlobal(_ x: Ref<MutableCell<CInt>>) -> CInt {
  global = 5
  x.value.value = 7
  return global
}

@cxx @implementation
func readAroundCallback(_ x: Ref<Cell<CInt>>) -> CInt {
  let before = x.value.value
  bump()
  return x.value.value &- before
}


// Non-trivial and move-only referents are reached in place.

@cxx @implementation
func readTracked(_ t: Ref<Cell<Tracked>>) -> CInt {
  return t.value.withUnsafePointer { $0.pointee.value }
}

@cxx @implementation
func assignTracked(_ dst: Ref<MutableCell<Tracked>>,
                   _ src: Ref<Cell<Tracked>>) {
  dst.value.value = src.value.value
}

@cxx @implementation
func bumpMoveOnly(_ m: Ref<MutableCell<MoveOnly>>) {
  m.value.withUnsafeMutablePointer { $0.pointee.value += 1 }
}

@cxx @implementation
func replaceMoveOnly(_ m: Ref<MutableCell<MoveOnly>>, _ v: CInt) {
  m.value.set(MoveOnly(v))
}


// Pointer slots.

@cxx @implementation
func reseatPtr(_ p: Ref<MutableCell<UnsafeMutablePointer<CInt>?>>,
               _ to: UnsafeMutablePointer<CInt>?) {
  p.value.value = to
}

@cxx @implementation
func readThroughPtr(_ p: Ref<Cell<UnsafeMutablePointer<CInt>>>)
    -> CInt {
  return p.value.value.pointee
}

@cxx @implementation
func reseatNode(_ p: Ref<MutableCell<Node>>, _ to: Node) {
  p.value.value = to
}


// A `__single` pointer that cannot be null is implemented like a reference:
// `T *` by a `Ref<MutableCell<T>>`, `const T *` by a `Ref<Cell<T>>`.

@cxx @implementation
func observeSingle(_ a: Ref<MutableCell<CInt>>,
                   _ b: Ref<MutableCell<CInt>>) -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

@cxx @implementation
func readTwiceSingle(_ a: Ref<Cell<CInt>>,
                     _ b: Ref<MutableCell<CInt>>) -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

@cxx @implementation
func bumpTrackedSingle(_ t: Ref<MutableCell<Tracked>>) {
  t.value.withUnsafeMutablePointer { $0.pointee.value += 1 }
}

@cxx @implementation
func reseatSingle(_ p: Ref<MutableCell<UnsafeMutablePointer<CInt>?>>,
                  _ to: UnsafeMutablePointer<CInt>?) {
  p.value.value = to
}

// A `__single` pointer that may be null is implemented by an optional `Ref`.

@cxx @implementation
func readNullableSingle(_ p: Ref<Cell<CInt>>?) -> CInt {
  guard let p else { return -1 }
  return p.value.value
}

@cxx @implementation
func bumpNullableSingle(_ p: Ref<MutableCell<CInt>>?) {
  if let p { p.value.value += 1 }
}

// A typedef of the reference or of the `__single` pointer, or a typealias of
// the cell or of the `Ref`, changes nothing.

typealias IntCell = MutableCell<CInt>
typealias IntCellRef = Ref<MutableCell<CInt>>

@cxx @implementation
func bumpThroughTypedef(_ x: Ref<IntCell>) { x.value.value += 1 }

@cxx @implementation
func readThroughTypedef(_ x: Ref<Cell<CInt>>) -> CInt { return x.value.value }

@cxx @implementation
func bumpSingleThroughTypedef(_ x: IntCellRef) { x.value.value += 1 }

// A `Ref` is copyable: its ownership does not matter.

@cxx @implementation
func borrowingRef(_ x: borrowing Ref<Cell<CInt>>) -> CInt {
  return x.value.value
}

@cxx @implementation
func consumingRef(_ x: consuming Ref<MutableCell<CInt>>) { x.value.value += 1 }

@cxx @implementation
func consumingSingle(_ x: consuming Ref<MutableCell<CInt>>) {
  x.value.value += 1
}

// A reference or a `__single` pointer to a function pointer is a slot.

@cxx @implementation
func reseatCallback(
    _ slot: Ref<MutableCell<@convention(c) (CInt) -> Void>>,
    _ to: @convention(c) (CInt) -> Void) {
  slot.value.value = to
}

@cxx @implementation
func reseatCallbackSingle(
    _ slot: Ref<MutableCell<@convention(c) (CInt) -> Void>>,
    _ to: @convention(c) (CInt) -> Void) {
  slot.value.value = to
}

// A cell requires no `@unsafe`. An instance method and a member operator of
// a value type are `@unsafe` for their `self`, as without a cell.

extension Counter {
  @cxx @implementation
  static func reset(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = 0
  }

  @unsafe @cxx @implementation
  func addTo(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += count
  }

  @cxx @implementation
  static func resetSingle(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = 0
  }

  @unsafe @cxx @implementation
  func addToSingle(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += count
  }

  @unsafe @cxx @implementation
  mutating func absorb(_ x: Ref<Cell<CInt>>) {
    count += x.value.value
  }
}

extension ns {
  @cxx @implementation
  static func increment(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += 1
  }
}

extension Vector {
  @unsafe @cxx(`operator+=`) @implementation
  mutating func add(_ rhs: Ref<Cell<Vector>>)
      -> UnsafeMutablePointer<Vector> {
    x += rhs.value.value.x
    y += rhs.value.value.y
    return withUnsafeMutablePointer(to: &self) { $0 }
  }
}

@cxx @implementation
func == (a: Ref<Cell<Vector>>, b: Ref<Cell<Vector>>) -> Bool {
  return a.value.value.x == b.value.value.x &&
         a.value.value.y == b.value.value.y
}


// A `MutableCell` or a `Cell` picks the reference among overloads.

// expected-note@+2{{previously implemented here}}
@cxx @implementation
func pick(_ x: Ref<MutableCell<CInt>>) -> CInt { return x.value.value }

@cxx @implementation
func pick(_ x: UnsafeMutablePointer<CInt>) -> CInt { return x.pointee }

// The projection spells the same overload as the `MutableCell`.
// expected-error@+1{{duplicate implementation of imported global function 'pick'}}
@unsafe @cxx(pick) @implementation
func pickAgain(_ x: inout CInt) -> CInt { return x }

@cxx @implementation
func project(_ x: Ref<Cell<CInt>>) -> CInt { return x.value.value }

// A by-value `CInt` matches both overloads, as without the `Cell`.
// expected-error@+1{{global function 'project' could implement any of several imported overloads of 'project' that have the same signature in Swift}}
@cxx @implementation
func project(_ x: CInt) -> CInt { return x }


// A `MutableCell` spells the `__single` pointer and the pointer itself: one
// implementation.

// expected-note@+2{{previously implemented here}}
@cxx @implementation
func pickSingle(_ x: Ref<MutableCell<CInt>>) -> CInt { return x.value.value }

// expected-error@+1{{duplicate implementation of imported global function 'pickSingle'}}
@cxx(pickSingle) @implementation
func pickSingleAgain(_ x: UnsafeMutablePointer<CInt>) -> CInt {
  return x.pointee
}

// A `MutableCell` cannot tell a reference from a `__single` pointer.
// expected-error@+1{{global function 'choose' could implement any of several imported overloads of 'choose' that have the same signature in Swift}}
@cxx @implementation
func choose(_ x: Ref<MutableCell<CInt>>) -> CInt { return x.value.value }


// A lifetimebound `const T &`: the dependence is the header's.

@cxx @implementation
@_lifetime(borrow x)
func viewInt(_ x: Ref<Cell<CInt>>) -> IntView {
  let p = x.value.withUnsafePointer { $0 }
  return _overrideLifetime(IntView(value: p), copying: x)
}


// Rejected: a `Ref` that does not spell the parameter.

// An `inout` `Ref` is a reference to the `Ref`.
// expected-error@+2{{does not match type '(inout CInt) -> Void' (aka '(inout Int32) -> ()') declared by the header}}
@cxx @implementation
func inoutRef(_ x: inout Ref<MutableCell<CInt>>) {}

// A cell that is not in a `Ref`.
// expected-error@+2{{global function cannot be marked '@cxx' because the type of the parameter cannot be represented in C++}}
@cxx @implementation
func bareCell(_ x: borrowing MutableCell<CInt>) {} // expected-note{{Swift structs cannot be represented in C++}}

// A `Ref` of something else.
// expected-error@+2{{global function cannot be marked '@cxx' because the type of the parameter cannot be represented in C++}}
@cxx @implementation
func refOfValue(_ x: Ref<CInt>) {} // expected-note{{Swift structs cannot be represented in C++}}

// expected-error@+2{{global function 'mutableCellForConstRef' of type '(Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>) -> ()') does not match type '(CInt) -> Void' (aka '(Int32) -> ()') declared by the header}}
@cxx @implementation
func mutableCellForConstRef(_ x: Ref<MutableCell<CInt>>) {}

// expected-error@+2{{global function 'cellForRef' of type '(Ref<Cell<CInt>>) -> ()' (aka '(Ref<Cell<Int32>>) -> ()') does not match type '(inout CInt) -> Void' (aka '(inout Int32) -> ()') declared by the header}}
@cxx @implementation
func cellForRef(_ x: Ref<Cell<CInt>>) {}

// expected-error@+2{{global function 'cellForValue' of type '(Ref<Cell<CInt>>) -> ()' (aka '(Ref<Cell<Int32>>) -> ()') does not match type '(CInt) -> Void' (aka '(Int32) -> ()') declared by the header}}
@cxx @implementation
func cellForValue(_ x: Ref<Cell<CInt>>) {}

// expected-error@+2{{global function 'mutableCellForPointer' of type '(Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@cxx @implementation
func mutableCellForPointer(_ x: Ref<MutableCell<CInt>>) {}

// expected-error@+2{{global function 'cellWrongReferent' of type '(Ref<MutableCell<CLongLong>>) -> ()' (aka '(Ref<MutableCell<Int64>>) -> ()') does not match type '(inout CInt) -> Void' (aka '(inout Int32) -> ()') declared by the header}}
@cxx @implementation
func cellWrongReferent(_ x: Ref<MutableCell<CLongLong>>) {}

// A reference to an object of foreign reference type imports as the object.
// expected-error@+2{{global function 'mutableCellForNodeRef' of type '(Ref<MutableCell<Node>>) -> ()' does not match type '(Node) -> Void' declared by the header}}
@cxx @implementation
func mutableCellForNodeRef(_ n: Ref<MutableCell<Node>>) {}

// expected-error@+2{{global function 'cellForNodeRef' of type '(Ref<Cell<Node>>) -> ()' does not match type '(Node) -> Void' declared by the header}}
@cxx @implementation
func cellForNodeRef(_ n: Ref<Cell<Node>>) {}


// The optional says that the `__single` pointer may be null; a reference
// cannot be.
// expected-error@+2{{global function 'mutableCellForNullableSingle' of type '(Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>?) -> Void' (aka '(Optional<UnsafeMutablePointer<Int32>>) -> ()') declared by the header}}
@cxx @implementation
func mutableCellForNullableSingle(_ x: Ref<MutableCell<CInt>>) {}

// expected-error@+2{{global function 'optionalRefForSingle' of type '(Ref<MutableCell<CInt>>?) -> ()' (aka '(Optional<Ref<MutableCell<Int32>>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@cxx @implementation
func optionalRefForSingle(_ x: Ref<MutableCell<CInt>>?) {}

// expected-error@+2{{global function 'optionalRefForRef' of type '(Ref<MutableCell<CInt>>?) -> ()' (aka '(Optional<Ref<MutableCell<Int32>>>) -> ()') does not match type '(inout CInt) -> Void' (aka '(inout Int32) -> ()') declared by the header}}
@cxx @implementation
func optionalRefForRef(_ x: Ref<MutableCell<CInt>>?) {}

// expected-error@+2{{global function 'mutableCellForConstSingle' of type '(Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>) -> ()') does not match type '(UnsafePointer<CInt>) -> Void' (aka '(UnsafePointer<Int32>) -> ()') declared by the header}}
@cxx @implementation
func mutableCellForConstSingle(_ x: Ref<MutableCell<CInt>>) {}

// expected-error@+2{{global function 'cellForSingle' of type '(Ref<Cell<CInt>>) -> ()' (aka '(Ref<Cell<Int32>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@cxx @implementation
func cellForSingle(_ x: Ref<Cell<CInt>>) {}

// A pointer to an object of foreign reference type imports as the object.
// expected-error@+2{{global function 'mutableCellForNodeSingle' of type '(Ref<MutableCell<Node>>) -> ()' does not match type '(Node) -> Void' declared by the header}}
@cxx @implementation
func mutableCellForNodeSingle(_ n: Ref<MutableCell<Node>>) {}

// A reference or a `__single` pointer to a function imports as the function.
// expected-error@+2{{global function 'mutableCellForFunctionRef' of type '(Ref<MutableCell<@convention(c) (CInt) -> Void>>) -> ()' (aka '(Ref<MutableCell<@convention(c) (Int32) -> ()>>) -> ()') does not match type '(@convention(c) (CInt) -> Void) -> Void' (aka '(@convention(c) (Int32) -> ()) -> ()') declared by the header}}
@cxx @implementation
func mutableCellForFunctionRef(
    _ f: Ref<MutableCell<@convention(c) (CInt) -> Void>>) {}

// expected-error@+2{{global function 'mutableCellForFunctionSingle' of type '(Ref<MutableCell<@convention(c) (CInt) -> Void>>) -> ()' (aka '(Ref<MutableCell<@convention(c) (Int32) -> ()>>) -> ()') does not match type '(@convention(c) (CInt) -> Void) -> Void' (aka '(@convention(c) (Int32) -> ()) -> ()') declared by the header}}
@cxx @implementation
func mutableCellForFunctionSingle(
    _ f: Ref<MutableCell<@convention(c) (CInt) -> Void>>) {}


// A cell next to an object of foreign reference type requires no `@unsafe`
// either.

@cxx @implementation
func takesNode(_ x: Ref<MutableCell<CInt>>, _ n: Node) -> CInt { return 0 }


// Rejected without `@unsafe`, as without a cell: a reference spelled with
// the projection. The `self` of a value type gets a warning.

// expected-error@+2{{global function 'mixedSpellings' must be marked '@unsafe' to implement C++ function 'mixedSpellings'}}{{-1:1-1=@unsafe }}
@cxx @implementation
func mixedSpellings(
  _ a: Ref<MutableCell<CInt>>,
  _ b: inout CInt // expected-note{{C++ callers may violate exclusive access to 'inout' parameter 'b'}}
) -> CInt { return 0 }

extension Rejections {
  // expected-warning@+3{{instance method 'addTo' should be marked '@unsafe' to implement C++ function 'addTo'}}{{-1:3-3=@unsafe }}
  // expected-note@+2{{C++ code may modify 'self' through another reference during the call}}
  @cxx @implementation
  func addTo(_ x: Ref<MutableCell<CInt>>) {}
}
