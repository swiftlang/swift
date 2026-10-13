// C++ reference and `__single` pointer parameters spelled `MutableCell` and
// `Cell`.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}cells.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_Lifetimes

import Cells


// `T &` is implemented by a `borrowing MutableCell<T>`, `const T &` by a
// `borrowing Cell<T>`, without `@unsafe`.

@cxx @implementation
func observe(_ a: borrowing MutableCell<CInt>, _ b: borrowing MutableCell<CInt>) -> CInt {
  a.value = 1
  b.value = 2
  return a.value
}

@cxx @implementation
func readTwice(_ a: borrowing Cell<CInt>, _ b: borrowing MutableCell<CInt>)
    -> CInt {
  let x = a.value
  b.value = x &+ 99
  return a.value &+ x
}

@cxx @implementation
func observeGlobal(_ x: borrowing MutableCell<CInt>) -> CInt {
  global = 5
  x.value = 7
  return global
}

@cxx @implementation
func readAroundCallback(_ x: borrowing Cell<CInt>) -> CInt {
  let before = x.value
  bump()
  return x.value &- before
}


// Non-trivial and move-only referents are reached in place.

@cxx @implementation
func readTracked(_ t: borrowing Cell<Tracked>) -> CInt {
  return t.withUnsafePointer { $0.pointee.value }
}

@cxx @implementation
func assignTracked(_ dst: borrowing MutableCell<Tracked>,
                   _ src: borrowing Cell<Tracked>) {
  dst.value = src.value
}

@cxx @implementation
func bumpMoveOnly(_ m: borrowing MutableCell<MoveOnly>) {
  m.withUnsafeMutablePointer { $0.pointee.value += 1 }
}

@cxx @implementation
func replaceMoveOnly(_ m: borrowing MutableCell<MoveOnly>, _ v: CInt) {
  m.set(MoveOnly(v))
}


// Pointer slots. A parameter of foreign reference type requires `@unsafe`.

@cxx @implementation
func reseatPtr(_ p: borrowing MutableCell<UnsafeMutablePointer<CInt>?>,
               _ to: UnsafeMutablePointer<CInt>?) {
  p.value = to
}

@cxx @implementation
func readThroughPtr(_ p: borrowing Cell<UnsafeMutablePointer<CInt>>)
    -> CInt {
  return p.value.pointee
}

@unsafe @cxx @implementation
func reseatNode(_ p: borrowing MutableCell<Node>, _ to: Node) {
  p.value = to
}


// A `__single` pointer that cannot be null is implemented like a reference:
// `T *` by a `borrowing MutableCell<T>`, `const T *` by a `borrowing Cell<T>`.

@cxx @implementation
func observeSingle(_ a: borrowing MutableCell<CInt>,
                   _ b: borrowing MutableCell<CInt>) -> CInt {
  a.value = 1
  b.value = 2
  return a.value
}

@cxx @implementation
func readTwiceSingle(_ a: borrowing Cell<CInt>,
                     _ b: borrowing MutableCell<CInt>) -> CInt {
  let x = a.value
  b.value = x &+ 99
  return a.value &+ x
}

@cxx @implementation
func bumpTrackedSingle(_ t: borrowing MutableCell<Tracked>) {
  t.withUnsafeMutablePointer { $0.pointee.value += 1 }
}

@cxx @implementation
func reseatSingle(_ p: borrowing MutableCell<UnsafeMutablePointer<CInt>?>,
                  _ to: UnsafeMutablePointer<CInt>?) {
  p.value = to
}

// A pointer that no cell spells is not checked, e.g. the `self` of a function
// imported as a member.
extension Gauge {
  @cxx(gaugeRaise) @implementation
  mutating func raise() {
    level += 1
  }
}


// A static method and a namespace member need no `@unsafe`; an instance
// method and a member operator do.

extension Counter {
  @cxx @implementation
  static func reset(_ x: borrowing MutableCell<CInt>) {
    x.value = 0
  }

  @unsafe @cxx @implementation
  func addTo(_ x: borrowing MutableCell<CInt>) {
    x.value += count
  }

  @cxx @implementation
  static func resetSingle(_ x: borrowing MutableCell<CInt>) {
    x.value = 0
  }

  @unsafe @cxx @implementation
  func addToSingle(_ x: borrowing MutableCell<CInt>) {
    x.value += count
  }

  @unsafe @cxx @implementation
  mutating func absorb(_ x: borrowing Cell<CInt>) {
    count += x.value
  }
}

extension ns {
  @cxx @implementation
  static func increment(_ x: borrowing MutableCell<CInt>) {
    x.value += 1
  }
}

extension Vector {
  @unsafe @cxx(`operator+=`) @implementation
  mutating func add(_ rhs: borrowing Cell<Vector>)
      -> UnsafeMutablePointer<Vector> {
    x += rhs.value.x
    y += rhs.value.y
    return withUnsafeMutablePointer(to: &self) { $0 }
  }
}

@cxx @implementation
func == (a: borrowing Cell<Vector>, b: borrowing Cell<Vector>)
    -> Bool {
  return a.value.x == b.value.x && a.value.y == b.value.y
}


// A `MutableCell` or a `Cell` picks the reference among overloads.

// expected-note@+2{{previously implemented here}}
@cxx @implementation
func pick(_ x: borrowing MutableCell<CInt>) -> CInt { return x.value }

@cxx @implementation
func pick(_ x: UnsafeMutablePointer<CInt>) -> CInt { return x.pointee }

// The projection spells the same overload as the `MutableCell`.
// expected-error@+1{{duplicate implementation of imported global function 'pick'}}
@unsafe @cxx(pick) @implementation
func pickAgain(_ x: inout CInt) -> CInt { return x }

@cxx @implementation
func project(_ x: borrowing Cell<CInt>) -> CInt { return x.value }

// A by-value `CInt` matches both overloads, as without the `Cell`.
// expected-error@+1{{global function 'project' could implement any of several imported overloads of 'project' that have the same signature in Swift}}
@cxx @implementation
func project(_ x: CInt) -> CInt { return x }


// A `MutableCell` spells the `__single` pointer and the pointer itself: one
// implementation.

// expected-note@+2{{previously implemented here}}
@cxx @implementation
func pickSingle(_ x: borrowing MutableCell<CInt>) -> CInt { return x.value }

// expected-error@+1{{duplicate implementation of imported global function 'pickSingle'}}
@cxx(pickSingle) @implementation
func pickSingleAgain(_ x: UnsafeMutablePointer<CInt>) -> CInt {
  return x.pointee
}

// A `MutableCell` cannot tell a reference from a `__single` pointer.
// expected-error@+1{{global function 'choose' could implement any of several imported overloads of 'choose' that have the same signature in Swift}}
@cxx @implementation
func choose(_ x: borrowing MutableCell<CInt>) -> CInt { return x.value }


// A lifetimebound `const T &`: the dependence is the header's.

@cxx @implementation
@_lifetime(borrow x)
func viewInt(_ x: borrowing Cell<CInt>) -> IntView {
  let p = x.withUnsafePointer { $0 }
  return _overrideLifetime(IntView(value: p), borrowing: x)
}


// Rejected: a `MutableCell` or `Cell` that is not `borrowing`.

// expected-error@+2{{global function 'consumingMutableCell' cannot implement C++ function 'consumingMutableCell' because parameter 'x' must be 'borrowing' to match a C++ reference}}{{32-41=borrowing}}
@cxx @implementation
func consumingMutableCell(_ x: consuming MutableCell<CInt>) {}

// expected-error@+2{{global function 'inoutMutableCell' cannot implement C++ function 'inoutMutableCell' because parameter 'x' must be 'borrowing' to match a C++ reference}}{{28-33=borrowing}}
@cxx @implementation
func inoutMutableCell(_ x: inout MutableCell<CInt>) {}

// expected-error@+2{{global function 'consumingCell' cannot implement C++ function 'consumingCell' because parameter 'x' must be 'borrowing' to match a C++ 'const' reference}}{{25-34=borrowing}}
@cxx @implementation
func consumingCell(_ x: consuming Cell<CInt>) {}


// expected-error@+2{{global function 'consumingSingle' cannot implement C++ function 'consumingSingle' because parameter 'x' must be 'borrowing' to match a '__single' pointer}}{{27-36=borrowing}}
@cxx @implementation
func consumingSingle(_ x: consuming MutableCell<CInt>) {}


// Rejected: a `MutableCell` or `Cell` that does not spell the parameter.

// expected-error@+2{{global function 'mutableCellForConstRef' of type '(borrowing MutableCell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>) -> ()') does not match type '(CInt) -> Void' (aka '(Int32) -> ()') declared by the header}}
@cxx @implementation
func mutableCellForConstRef(_ x: borrowing MutableCell<CInt>) {}

// expected-error@+2{{global function 'cellForRef' of type '(borrowing Cell<CInt>) -> ()' (aka '(borrowing Cell<Int32>) -> ()') does not match type '(inout CInt) -> Void' (aka '(inout Int32) -> ()') declared by the header}}
@cxx @implementation
func cellForRef(_ x: borrowing Cell<CInt>) {}

// expected-error@+2{{global function 'cellForValue' of type '(borrowing Cell<CInt>) -> ()' (aka '(borrowing Cell<Int32>) -> ()') does not match type '(CInt) -> Void' (aka '(Int32) -> ()') declared by the header}}
@cxx @implementation
func cellForValue(_ x: borrowing Cell<CInt>) {}

// expected-error@+2{{global function 'mutableCellForPointer' of type '(borrowing MutableCell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@cxx @implementation
func mutableCellForPointer(_ x: borrowing MutableCell<CInt>) {}

// expected-error@+2{{global function 'cellWrongReferent' of type '(borrowing MutableCell<CLongLong>) -> ()' (aka '(borrowing MutableCell<Int64>) -> ()') does not match type '(inout CInt) -> Void' (aka '(inout Int32) -> ()') declared by the header}}
@cxx @implementation
func cellWrongReferent(_ x: borrowing MutableCell<CLongLong>) {}

// A reference to an object of foreign reference type imports as the object.
// expected-error@+2{{global function 'mutableCellForNodeRef' of type '(borrowing MutableCell<Node>) -> ()' does not match type '(Node) -> Void' declared by the header}}
@cxx @implementation
func mutableCellForNodeRef(_ n: borrowing MutableCell<Node>) {}

// expected-error@+2{{global function 'cellForNodeRef' of type '(borrowing Cell<Node>) -> ()' does not match type '(Node) -> Void' declared by the header}}
@cxx @implementation
func cellForNodeRef(_ n: borrowing Cell<Node>) {}


// A `__single` pointer that may be null imports as an optional pointer.
// expected-error@+2{{global function 'mutableCellForNullableSingle' of type '(borrowing MutableCell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>) -> ()') does not match type '(UnsafeMutablePointer<CInt>?) -> Void' (aka '(Optional<UnsafeMutablePointer<Int32>>) -> ()') declared by the header}}
@cxx @implementation
func mutableCellForNullableSingle(_ x: borrowing MutableCell<CInt>) {}

// expected-error@+2{{global function 'mutableCellForConstSingle' of type '(borrowing MutableCell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>) -> ()') does not match type '(UnsafePointer<CInt>) -> Void' (aka '(UnsafePointer<Int32>) -> ()') declared by the header}}
@cxx @implementation
func mutableCellForConstSingle(_ x: borrowing MutableCell<CInt>) {}

// expected-error@+2{{global function 'cellForSingle' of type '(borrowing Cell<CInt>) -> ()' (aka '(borrowing Cell<Int32>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@cxx @implementation
func cellForSingle(_ x: borrowing Cell<CInt>) {}

// A pointer to an object of foreign reference type imports as the object.
// expected-error@+2{{global function 'mutableCellForNodeSingle' of type '(borrowing MutableCell<Node>) -> ()' does not match type '(Node) -> Void' declared by the header}}
@cxx @implementation
func mutableCellForNodeSingle(_ n: borrowing MutableCell<Node>) {}


// Rejected: implementations that are not marked `@unsafe`.

// expected-error@+2{{global function 'mixedSpellings' must be marked '@unsafe' to implement C++ function 'mixedSpellings'}}{{-1:1-1=@unsafe }}
@cxx @implementation
func mixedSpellings(
  _ a: borrowing MutableCell<CInt>,
  _ b: inout CInt // expected-note{{C++ callers may violate exclusive access to 'inout' parameter 'b'}}
) -> CInt { return 0 }

// expected-error@+2{{global function 'takesNode' must be marked '@unsafe' to implement C++ function 'takesNode'}}{{-1:1-1=@unsafe }}
@cxx @implementation
func takesNode(
  _ x: borrowing MutableCell<CInt>, // expected-note{{C++ callers may pass a reference into an object of foreign reference type as parameter 'x'}}
  _ n: Node
) -> CInt { return 0 }

// expected-error@+2{{global function 'takesNodeSlot' must be marked '@unsafe' to implement C++ function 'takesNodeSlot'}}{{-1:1-1=@unsafe }}
@cxx @implementation
func takesNodeSlot(
  _ slot: borrowing MutableCell<Node>, // expected-note{{C++ callers may pass a reference into an object of foreign reference type as parameter 'slot'}}
  _ x: borrowing MutableCell<CInt> // expected-note{{C++ callers may pass a reference into an object of foreign reference type as parameter 'x'}}
) {}

// expected-error@+2{{global function 'takesNodeSingle' must be marked '@unsafe' to implement C++ function 'takesNodeSingle'}}{{-1:1-1=@unsafe }}
@cxx @implementation
func takesNodeSingle(
  _ x: borrowing MutableCell<CInt>, // expected-note{{C++ callers may pass a pointer into an object of foreign reference type as parameter 'x'}}
  _ n: Node
) -> CInt { return 0 }

extension Rejections {
  // expected-error@+3{{instance method 'addTo' must be marked '@unsafe' to implement C++ function 'addTo'}}{{-1:3-3=@unsafe }}
  // expected-note@+2{{C++ code may modify 'self' through another reference during the call}}
  @cxx @implementation
  func addTo(
    _ x: borrowing MutableCell<CInt> // expected-note{{C++ callers may pass a reference into 'self' as parameter 'x'}}
  ) {}

  // expected-error@+3{{instance method 'absorb' must be marked '@unsafe' to implement C++ function 'absorb'}}{{-1:3-3=@unsafe }}
  // expected-note@+2{{C++ code may violate exclusive access to 'self' during the call}}
  @cxx @implementation
  mutating func absorb(
    _ x: borrowing Cell<CInt> // expected-note{{C++ callers may pass a reference into 'self' as parameter 'x'}}
  ) {}

  // expected-error@+3{{instance method 'add' must be marked '@unsafe' to implement C++ function 'operator+='}}{{-1:3-3=@unsafe }}
  // expected-note@+2{{C++ code may violate exclusive access to 'self' during the call}}
  @cxx(`operator+=`) @implementation
  mutating func add(
    _ rhs: borrowing Cell<Rejections> // expected-note{{C++ callers may pass a reference into 'self' as parameter 'rhs'}}
  ) -> UnsafeMutablePointer<Rejections> {
    return withUnsafeMutablePointer(to: &self) { $0 }
  }

  // expected-error@+3{{instance method 'addToSingle' must be marked '@unsafe' to implement C++ function 'addToSingle'}}{{-1:3-3=@unsafe }}
  // expected-note@+2{{C++ code may modify 'self' through another reference during the call}}
  @cxx @implementation
  func addToSingle(
    _ x: borrowing MutableCell<CInt> // expected-note{{C++ callers may pass a pointer into 'self' as parameter 'x'}}
  ) {}
}
