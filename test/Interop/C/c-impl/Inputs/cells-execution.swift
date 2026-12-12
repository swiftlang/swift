import CCells

// Aliasing pointers and storage the body reaches otherwise.

@c @implementation
public func observe(_ a: borrowing MutableCell<CInt>,
                    _ b: borrowing MutableCell<CInt>) -> CInt {
  a.value = 1
  b.value = 2
  return a.value
}

@c @implementation
public func readTwice(_ a: borrowing Cell<CInt>,
                      _ b: borrowing MutableCell<CInt>) -> CInt {
  let x = a.value
  b.value = x &+ 99
  return a.value &+ x
}

@c @implementation
public func observeGlobal(_ x: borrowing MutableCell<CInt>) -> CInt {
  global = 5
  x.value = 7
  return global
}

@c @implementation
public func readGlobal(_ x: borrowing Cell<CInt>) -> CInt {
  let before = x.value
  global = before &+ 1
  return x.value
}

@c @implementation
public func readAroundCallback(_ x: borrowing Cell<CInt>) -> CInt {
  let before = x.value
  bump()
  return x.value &- before
}

@c @implementation
public func writeAroundCallback(_ x: borrowing MutableCell<CInt>) -> CInt {
  x.value = 10
  bump()
  return x.value
}

// A struct and a pointer slot.

@c @implementation
public func moveBy(_ p: borrowing MutableCell<Point>, _ dx: CInt, _ dy: CInt) {
  p.value = Point(x: p.value.x &+ dx, y: p.value.y &+ dy)
}

@c @implementation
public func reseat(_ p: borrowing MutableCell<UnsafeMutablePointer<CInt>?>,
                   _ to: UnsafeMutablePointer<CInt>?) {
  p.value = to
}

// An implementation without a cell.

@c @implementation
public func fill(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ value: CInt) {
  for i in 0..<Int(n) {
    p[i] = value
  }
}
