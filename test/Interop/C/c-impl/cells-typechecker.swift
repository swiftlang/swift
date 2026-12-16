// `__single` pointer parameters of a C function spelled `MutableCell` and
// `Cell`.

// RUN: %target-typecheck-verify-swift \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}cells.h \
// RUN:   -I %S%{fs-sep}Inputs

import CCells


// A `__single` pointer that cannot be null is implemented by a cell:
// `T *` by a `borrowing MutableCell<T>`, `const T *` by a `borrowing Cell<T>`.

@c @implementation
func observe(_ a: borrowing MutableCell<CInt>,
             _ b: borrowing MutableCell<CInt>) -> CInt {
  a.value = 1
  b.value = 2
  return a.value
}

@c @implementation
func readTwice(_ a: borrowing Cell<CInt>,
               _ b: borrowing MutableCell<CInt>) -> CInt {
  let x = a.value
  b.value = x &+ 99
  return a.value &+ x
}

@c @implementation
func observeGlobal(_ x: borrowing MutableCell<CInt>) -> CInt {
  global = 5
  x.value = 7
  return global
}

@c @implementation
func readAroundCallback(_ x: borrowing Cell<CInt>) -> CInt {
  let before = x.value
  bump()
  return x.value &- before
}


// A struct and a pointer slot.

@c @implementation
func moveBy(_ p: borrowing MutableCell<Point>, _ dx: CInt, _ dy: CInt) {
  p.value = Point(x: p.value.x &+ dx, y: p.value.y &+ dy)
}

@c @implementation
func reseat(_ p: borrowing MutableCell<UnsafeMutablePointer<CInt>?>,
            _ to: UnsafeMutablePointer<CInt>?) {
  p.value = to
}


// A `MutableCell` spells the `__single` pointer and the pointer itself: one
// implementation.

// expected-note@+2{{previously implemented here}}
@c @implementation
func pick(_ x: borrowing MutableCell<CInt>) -> CInt { return x.value }

// expected-error@+1{{duplicate implementation of imported global function 'pick'}}
@c @implementation
func pick(_ x: UnsafeMutablePointer<CInt>) -> CInt { return x.pointee }


// A cell spells a pointer of the declaration that the function implements: a
// `@c` function that implements none cannot have one.

// expected-error@+2{{global function cannot be marked '@c' because the type of the parameter cannot be represented in C}}
@c
func exported(_ x: borrowing MutableCell<CInt>) {} // expected-note{{Swift structs cannot be represented in C}}


// Rejected: a `MutableCell` that is not `borrowing`.

// expected-error@+2{{global function 'consumingCell' cannot implement C function 'consumingCell' because parameter 'x' must be 'borrowing' to match a '__single' pointer}}{{25-34=borrowing}}
@c @implementation
func consumingCell(_ x: consuming MutableCell<CInt>) {}


// Rejected: a `MutableCell` or `Cell` that does not spell the parameter.

// A `__single` pointer that may be null imports as an optional pointer.
// expected-error@+2{{global function 'cellForNullable' of type '(borrowing MutableCell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>) -> ()') does not match type '(UnsafeMutablePointer<CInt>?) -> Void' (aka '(Optional<UnsafeMutablePointer<Int32>>) -> ()') declared by the header}}
@c @implementation
func cellForNullable(_ x: borrowing MutableCell<CInt>) {}

// expected-error@+2{{global function 'cellForPointer' of type '(borrowing MutableCell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@c @implementation
func cellForPointer(_ x: borrowing MutableCell<CInt>) {}

// expected-error@+2{{global function 'mutableCellForConst' of type '(borrowing MutableCell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>) -> ()') does not match type '(UnsafePointer<CInt>) -> Void' (aka '(UnsafePointer<Int32>) -> ()') declared by the header}}
@c @implementation
func mutableCellForConst(_ x: borrowing MutableCell<CInt>) {}

// expected-error@+2{{global function 'cellForMutable' of type '(borrowing Cell<CInt>) -> ()' (aka '(borrowing Cell<Int32>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@c @implementation
func cellForMutable(_ x: borrowing Cell<CInt>) {}

// expected-error@+2{{global function 'cellForValue' of type '(borrowing Cell<CInt>) -> ()' (aka '(borrowing Cell<Int32>) -> ()') does not match type '(CInt) -> Void' (aka '(Int32) -> ()') declared by the header}}
@c @implementation
func cellForValue(_ x: borrowing Cell<CInt>) {}

// expected-error@+2{{global function 'cellWrongPointee' of type '(borrowing MutableCell<CLongLong>) -> ()' (aka '(borrowing MutableCell<Int64>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@c @implementation
func cellWrongPointee(_ x: borrowing MutableCell<CLongLong>) {}

// A pointer to an object of foreign reference type imports as the object.
// expected-error@+2{{global function 'cellForNode' of type '(borrowing MutableCell<Node>) -> ()' does not match type '(Node) -> Void' declared by the header}}
@c @implementation
func cellForNode(_ n: borrowing MutableCell<Node>) {}


// Rejected: an implementation that is not marked `@unsafe`.

// expected-error@+2{{global function 'takesNode' must be marked '@unsafe' to implement C function 'takesNode'}}{{-1:1-1=@unsafe }}
@c @implementation
func takesNode(
  _ x: borrowing MutableCell<CInt>, // expected-note{{C callers may pass a pointer into an object of foreign reference type as parameter 'x'}}
  _ n: Node
) -> CInt { return 0 }
