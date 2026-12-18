// `__single` pointer parameters of a C function spelled as a `Ref` of a
// `MutableCell` or of a `Cell`.

// RUN: %target-typecheck-verify-swift \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}cells.h \
// RUN:   -I %S%{fs-sep}Inputs

import CCells


// A `__single` pointer that cannot be null is implemented by a `Ref` of a
// cell: `T *` by a `Ref<MutableCell<T>>`, `const T *` by a `Ref<Cell<T>>`.

@c @implementation
func observe(_ a: Ref<MutableCell<CInt>>,
             _ b: Ref<MutableCell<CInt>>) -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

@c @implementation
func readTwice(_ a: Ref<Cell<CInt>>,
               _ b: Ref<MutableCell<CInt>>) -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

@c @implementation
func observeGlobal(_ x: Ref<MutableCell<CInt>>) -> CInt {
  global = 5
  x.value.value = 7
  return global
}

@c @implementation
func readAroundCallback(_ x: Ref<Cell<CInt>>) -> CInt {
  let before = x.value.value
  bump()
  return x.value.value &- before
}


// A struct and a pointer slot.

@c @implementation
func moveBy(_ p: Ref<MutableCell<Point>>, _ dx: CInt, _ dy: CInt) {
  p.value.value = Point(x: p.value.value.x &+ dx, y: p.value.value.y &+ dy)
}

@c @implementation
func reseat(_ p: Ref<MutableCell<UnsafeMutablePointer<CInt>?>>,
            _ to: UnsafeMutablePointer<CInt>?) {
  p.value.value = to
}


// A `__single` pointer that may be null is implemented by an optional `Ref`.

@c @implementation
func readNullable(_ p: Ref<Cell<CInt>>?) -> CInt {
  guard let p else { return -1 }
  return p.value.value
}

@c @implementation
func bumpNullable(_ p: Ref<MutableCell<CInt>>?) {
  if let p { p.value.value += 1 }
}


// A `MutableCell` spells the `__single` pointer and the pointer itself: one
// implementation.

// expected-note@+2{{previously implemented here}}
@c @implementation
func pick(_ x: Ref<MutableCell<CInt>>) -> CInt { return x.value.value }

// expected-error@+1{{duplicate implementation of imported global function 'pick'}}
@c @implementation
func pick(_ x: UnsafeMutablePointer<CInt>) -> CInt { return x.pointee }


// A cell spells a pointer of the declaration that the function implements: a
// `@c` function that implements none cannot have one.

// expected-error@+2{{global function cannot be marked '@c' because the type of the parameter cannot be represented in C}}
@c
func exported(_ x: Ref<MutableCell<CInt>>) {} // expected-note{{Swift structs cannot be represented in C}}


// Rejected: a `Ref` that does not spell the parameter.

// The optional says that the `__single` pointer may be null.
// expected-error@+2{{global function 'optionalForNonNull' of type '(Ref<MutableCell<CInt>>?) -> ()' (aka '(Optional<Ref<MutableCell<Int32>>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@c @implementation
func optionalForNonNull(_ x: Ref<MutableCell<CInt>>?) {}

// expected-error@+2{{global function 'cellForNullable' of type '(Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>?) -> Void' (aka '(Optional<UnsafeMutablePointer<Int32>>) -> ()') declared by the header}}
@c @implementation
func cellForNullable(_ x: Ref<MutableCell<CInt>>) {}

// expected-error@+2{{global function 'cellForPointer' of type '(Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@c @implementation
func cellForPointer(_ x: Ref<MutableCell<CInt>>) {}

// expected-error@+2{{global function 'mutableCellForConst' of type '(Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>) -> ()') does not match type '(UnsafePointer<CInt>) -> Void' (aka '(UnsafePointer<Int32>) -> ()') declared by the header}}
@c @implementation
func mutableCellForConst(_ x: Ref<MutableCell<CInt>>) {}

// expected-error@+2{{global function 'cellForMutable' of type '(Ref<Cell<CInt>>) -> ()' (aka '(Ref<Cell<Int32>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@c @implementation
func cellForMutable(_ x: Ref<Cell<CInt>>) {}

// expected-error@+2{{global function 'cellForValue' of type '(Ref<Cell<CInt>>) -> ()' (aka '(Ref<Cell<Int32>>) -> ()') does not match type '(CInt) -> Void' (aka '(Int32) -> ()') declared by the header}}
@c @implementation
func cellForValue(_ x: Ref<Cell<CInt>>) {}

// expected-error@+2{{global function 'cellWrongPointee' of type '(Ref<MutableCell<CLongLong>>) -> ()' (aka '(Ref<MutableCell<Int64>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
@c @implementation
func cellWrongPointee(_ x: Ref<MutableCell<CLongLong>>) {}

// A pointer to an object of foreign reference type imports as the object.
// expected-error@+2{{global function 'cellForNode' of type '(Ref<MutableCell<Node>>) -> ()' does not match type '(Node) -> Void' declared by the header}}
@c @implementation
func cellForNode(_ n: Ref<MutableCell<Node>>) {}


// A cell next to an object of foreign reference type requires no `@unsafe`.

@c @implementation
func takesNode(_ x: Ref<MutableCell<CInt>>, _ n: Node) -> CInt { return 0 }
